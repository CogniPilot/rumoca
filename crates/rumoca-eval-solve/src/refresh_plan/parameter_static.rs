//! Algebraic refresh targets that are static during continuous-time mode.

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use rumoca_ir_solve as solve;
use rumoca_ir_solve::{IndexIntervals, RefreshPlan};

use super::RefreshProgramAccess;
use rumoca_ir_solve::ContinuousStaticParameters;

pub(super) fn parameter_static_refresh_targets<A: RefreshProgramAccess + ?Sized>(
    plan: &RefreshPlan,
    block: &A,
    state_count: usize,
    continuous_static_parameters: ContinuousStaticParameters,
) -> BTreeSet<usize> {
    // Begin with the complete algebraic candidate set and remove every target
    // whose dependency closure reaches time, a state, or a non-candidate.
    // This greatest-fixed-point direction is load-bearing for parameter-only
    // algebraic loops: a closed simultaneous block can be static even though
    // none of its members is independently orderable from parameters first.
    // The rows of one program share its dependencies, derived once.
    let mut programs: Programs = BTreeMap::new();
    let candidates = plan
        .causal_rows()
        .iter()
        .map(|refresh_row| {
            let program = block.source_program(refresh_row.source()).map(|program| {
                let key = (program.as_ptr() as usize, program.len());
                programs
                    .entry(key)
                    .or_insert_with(|| ParameterStaticDependencies::derive(program));
                key
            });
            (refresh_row.target_index(), program)
        })
        .collect::<Vec<_>>();
    greatest_static_targets(
        &candidates,
        &programs,
        state_count,
        continuous_static_parameters,
    )
}

/// One program of a refresh block, by its storage.
type ProgramKey = (usize, usize);

/// The dependencies of each program, or `None` where they are not known.
type Programs = BTreeMap<ProgramKey, Option<ParameterStaticDependencies>>;

/// The targets of `candidates` that stay static: the greatest set in which
/// every target's program is known and reads only static parameters and
/// targets of the set (or its own target).
fn greatest_static_targets(
    candidates: &[(usize, Option<ProgramKey>)],
    programs: &Programs,
    state_count: usize,
    continuous_static_parameters: ContinuousStaticParameters,
) -> BTreeSet<usize> {
    let mut static_targets = candidates
        .iter()
        .map(|(target, _)| *target)
        .collect::<BTreeSet<_>>();
    // A target leaves the set when its program is unknown or reads anything
    // but static parameters and static algebraic targets (or itself). The
    // first pass rejects by that rule against the complete set; each target
    // that leaves then rejects the targets of every program reading it. The
    // rule only ever removes, so the set left is the greatest fixed point
    // whatever the order of removal.
    let mut rejected = candidates
        .iter()
        .filter(|(target, program)| {
            !program
                .and_then(|key| programs.get(&key)?.as_ref())
                .is_some_and(|dependencies| {
                    dependencies.independent(continuous_static_parameters)
                        && dependencies.reads_only(*target, state_count, &static_targets)
                })
        })
        .map(|(target, _)| *target)
        .collect::<Vec<_>>();
    let mut targets_of: BTreeMap<ProgramKey, Vec<usize>> = BTreeMap::new();
    for (target, program) in candidates {
        if let Some(key) = program {
            targets_of.entry(*key).or_default().push(*target);
        }
    }
    let mut readers: BTreeMap<usize, Vec<ProgramKey>> = BTreeMap::new();
    for (key, dependencies) in programs {
        for index in dependencies.iter().flat_map(|dependencies| &dependencies.y) {
            if *index >= state_count {
                readers.entry(*index).or_default().push(*key);
            }
        }
    }
    while let Some(removed) = rejected.pop() {
        if !static_targets.remove(&removed) {
            continue;
        }
        let reading = readers.get(&removed).into_iter().flatten();
        for target in reading.flat_map(|key| targets_of.get(key).into_iter().flatten()) {
            // A program may read its own target; that target is `removed`.
            if *target != removed && static_targets.contains(target) {
                rejected.push(*target);
            }
        }
    }
    static_targets
}

/// The dependencies of one refresh program, as unions over its outputs.
struct ParameterStaticDependencies {
    y: BTreeSet<usize>,
    parameters: Arc<IndexIntervals>,
    time: bool,
    seed: bool,
    effect: bool,
}

impl ParameterStaticDependencies {
    fn derive(program: &[solve::LinearOp]) -> Option<Self> {
        Some(Self {
            y: solve::StructuralPattern::derive_execution_y_dependency_union(program, None).ok()?,
            parameters: solve::StructuralPattern::derive_execution_p_dependency_ranges(
                program, None,
            )
            .ok()?,
            time: solve::StructuralPattern::execution_reads_time(program, None).ok()?,
            seed: solve::StructuralPattern::execution_reads_seed(program, None).ok()?,
            effect: solve::StructuralPattern::execution_has_effect(program, None).ok()?,
        })
    }

    /// Whether the program reads only static parameters and no time, seed, or
    /// effect.
    fn independent(&self, continuous_static_parameters: ContinuousStaticParameters) -> bool {
        continuous_static_parameters.contains_intervals(&self.parameters)
            && !self.time
            && !self.seed
            && !self.effect
    }

    /// Whether every solver value the program reads is a static algebraic
    /// target or `target`, the row's own.
    fn reads_only(
        &self,
        target: usize,
        state_count: usize,
        static_targets: &BTreeSet<usize>,
    ) -> bool {
        self.y.iter().all(|index| {
            *index == target || (*index >= state_count && static_targets.contains(index))
        })
    }

    #[cfg(test)]
    fn is_parameter_static(
        &self,
        target_index: usize,
        state_count: usize,
        static_targets: &BTreeSet<usize>,
        continuous_static_parameters: ContinuousStaticParameters,
    ) -> bool {
        self.independent(continuous_static_parameters)
            && self.reads_only(target_index, state_count, static_targets)
    }
}

#[cfg(test)]
pub(super) fn parameter_static_refresh_program(
    program: &[solve::LinearOp],
    target_index: usize,
    state_count: usize,
    static_targets: &BTreeSet<usize>,
    continuous_static_parameters: ContinuousStaticParameters,
) -> bool {
    ParameterStaticDependencies::derive(program).is_some_and(|dependencies| {
        dependencies.is_parameter_static(
            target_index,
            state_count,
            static_targets,
            continuous_static_parameters,
        )
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    const STATES: usize = 2;
    const PARAMETERS: ContinuousStaticParameters = ContinuousStaticParameters {
        immutable_prefix: 8,
        homotopy_endpoint: None,
    };

    fn reads(y: &[usize]) -> Option<ParameterStaticDependencies> {
        Some(ParameterStaticDependencies {
            y: y.iter().copied().collect(),
            parameters: Arc::default(),
            time: false,
            seed: false,
            effect: false,
        })
    }

    /// Whether the rule keeps `target` against the set `targets`.
    fn admitted(
        target: usize,
        program: Option<ProgramKey>,
        programs: &Programs,
        targets: &BTreeSet<usize>,
    ) -> bool {
        let dependencies = program.and_then(|key| programs.get(&key)?.as_ref());
        dependencies.is_some_and(|dependencies| {
            dependencies.independent(PARAMETERS) && dependencies.reads_only(target, STATES, targets)
        })
    }

    /// Candidates over `count` targets: rows of one program share its reads,
    /// and a few rows have no program.
    fn generated(
        count: usize,
        next: &mut impl FnMut(u64) -> usize,
    ) -> (Vec<(usize, Option<ProgramKey>)>, Programs) {
        let mut programs = BTreeMap::new();
        let mut candidates = Vec::new();
        for target in STATES..STATES + count {
            let key = (STATES + next(count as u64), 1);
            let known = next(9) != 0;
            if known && !programs.contains_key(&key) {
                let y: Vec<usize> = (0..next(3)).map(|_| 1 + next(count as u64 + 1)).collect();
                programs.insert(key, reads(&y));
            }
            candidates.push((target, known.then_some(key)));
        }
        (candidates, programs)
    }

    /// The definition, round by round: drop every target the rule rejects
    /// against the current set until none is dropped.
    fn by_rounds(
        candidates: &[(usize, Option<ProgramKey>)],
        programs: &Programs,
    ) -> BTreeSet<usize> {
        let mut targets: BTreeSet<usize> = candidates.iter().map(|(target, _)| *target).collect();
        loop {
            let kept: BTreeSet<usize> = candidates
                .iter()
                .filter(|(target, program)| {
                    targets.contains(target) && admitted(*target, *program, programs, &targets)
                })
                .map(|(target, _)| *target)
                .collect();
            let kept: BTreeSet<usize> = targets
                .iter()
                .copied()
                .filter(|target| {
                    candidates
                        .iter()
                        .filter(|(candidate, _)| candidate == target)
                        .all(|(candidate, _)| kept.contains(candidate))
                })
                .collect();
            if kept == targets {
                return targets;
            }
            targets = kept;
        }
    }

    #[test]
    fn a_rejected_target_rejects_its_readers_and_a_closed_loop_stays() {
        // 10 reads a state; 11 reads 10; 15 reads 11; 16 has no program and
        // 17 reads it. 12 and 13 read only each other, and 14 only itself.
        let programs = BTreeMap::from([
            ((10, 1), reads(&[0])),
            ((11, 1), reads(&[10])),
            ((12, 1), reads(&[13])),
            ((13, 1), reads(&[12])),
            ((14, 1), reads(&[14])),
            ((15, 1), reads(&[11, 12])),
            ((17, 1), reads(&[16])),
        ]);
        let mut candidates: Vec<_> = programs.keys().map(|key| (key.0, Some(*key))).collect();
        candidates.push((16, None));
        let targets = greatest_static_targets(&candidates, &programs, STATES, PARAMETERS);
        assert_eq!(targets, BTreeSet::from([12, 13, 14]));
        assert_eq!(targets, by_rounds(&candidates, &programs));
    }

    #[test]
    fn the_propagated_set_is_the_round_by_round_set_on_generated_graphs() {
        let mut state = 0x9e37_79b9_7f4a_7c15_u64;
        let mut next = |bound: u64| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state % bound) as usize
        };
        for _ in 0..200 {
            let count = 2 + next(14);
            let (candidates, programs) = generated(count, &mut next);
            assert_eq!(
                greatest_static_targets(&candidates, &programs, STATES, PARAMETERS),
                by_rounds(&candidates, &programs),
                "{candidates:?}"
            );
        }
    }

    #[test]
    fn an_unused_guard_keeps_its_input_and_time_in_the_static_certificate() {
        let parameter = crate::execution_read_tests::guarded_program(solve::LinearOp::LoadP {
            dst: 1,
            index: 9,
        });
        assert!(
            solve::StructuralPattern::derive_p_dependency_union(&parameter, None)
                .unwrap()
                .is_empty(),
            "the value-only union omits the guard input"
        );
        let reads = ParameterStaticDependencies::derive(&parameter).unwrap();
        assert_eq!(*reads.parameters, IndexIntervals::singleton(9));
        let time =
            crate::execution_read_tests::guarded_program(solve::LinearOp::LoadTime { dst: 1 });
        assert!(ParameterStaticDependencies::derive(&time).unwrap().time);
    }
}
