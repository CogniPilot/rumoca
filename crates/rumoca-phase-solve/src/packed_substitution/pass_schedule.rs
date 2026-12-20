//! Pass schedules of the folds of one literal invocation (SPEC_0040 SOLVE-C140).
//!
//! The bounded trace of the exact invocation runs to one top-level Fold.
//! There every carried Real element enters each pass as a fresh probe term,
//! so the terms a pass leaves in its carried elements and its deferred
//! assertions name exactly the elements it read, and every element whose
//! term changed is one it wrote. A carried Integer or Boolean element a pass
//! changes withholds the schedule: its later reads leave no term. Data,
//! anti and output dependences between passes then order them into levels.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{SolveOperation, SolvePureCallOwnerId};
use serde::Serialize;

use super::Trace;
use super::expression::{Cell, Value};
use crate::literal_call_inputs::LiteralCallInputs;

/// Work debited from one schedule trace.
const PROOF_WORK: usize = 4_000_000;
/// The largest array register the trace holds as separate terms.
const MAX_CELLS: usize = 4_096;
/// Probe inputs are numbered above every owner input, which counts owner
/// arguments. A quarter of the index range fits every target, 32-bit wasm
/// included.
pub(super) const PROBE_BASE: usize = 1 << (usize::BITS - 2);
/// Probe inputs reserved for each pass, one per carried value; a fold that
/// carries more would name another pass's probes, so it is refused.
const PASS_PROBES: usize = 4_096;

/// Carried elements, as (carried value, element).
type Elements = BTreeSet<(usize, usize)>;

/// The elements one pass read and wrote.
#[derive(Debug, Default)]
pub(super) struct PassAccess {
    reads: Elements,
    writes: Elements,
}

/// The fold a schedule trace stops at, and what its passes touched.
pub(super) struct FoldProbe<'source> {
    owner: SolvePureCallOwnerId,
    target: &'source SolveOperation,
    pub(super) passes: Option<ProbedPasses>,
}

/// What every pass of a probed fold touched, by rank; `observed` when some
/// pass left an assertion undecided.
pub(super) struct ProbedPasses {
    binders: Vec<i64>,
    passes: Vec<PassAccess>,
    observed: bool,
}

impl FoldProbe<'_> {
    pub(super) fn matches(
        &self,
        owner: Option<SolvePureCallOwnerId>,
        operation: &SolveOperation,
    ) -> bool {
        owner == Some(self.owner) && std::ptr::eq(self.target, operation)
    }
}

/// The levels of one fold's passes. A pass is named by its rank in the
/// fold's own order, which is also the order its faults are reported in;
/// `binders` holds each rank's binder value.
#[derive(Debug, Clone, Serialize)]
pub struct PassSchedule {
    pub binders: Vec<i64>,
    pub levels: Vec<Vec<usize>>,
    /// Some pass reports an undecided assertion through the observer. No
    /// pass then reads a carried element that any pass writes, so a target
    /// that ran the levels without the observer reruns the fold in pass
    /// order on a failure and reports exactly what the sequential fold does.
    pub observed: bool,
}

impl PassSchedule {
    pub fn passes(&self) -> usize {
        self.binders.len()
    }
}

/// Schedules of the top-level folds of an invocation, by operation ordinal,
/// for each fold whose passes split into fewer levels than passes.
pub fn prove_pass_schedules(invocation: &LiteralCallInputs<'_>) -> BTreeMap<usize, PassSchedule> {
    let table = invocation.call_table();
    let (owner, body) = invocation.site();
    let Some(definition) = table.owner(owner) else {
        return BTreeMap::new();
    };
    if !std::ptr::eq(definition.body(), body) || !body.assigned_state_types().is_empty() {
        return BTreeMap::new();
    }
    let mut schedules = BTreeMap::new();
    for (ordinal, issued) in body.operations().iter().enumerate() {
        let operation = issued.operation();
        let SolveOperation::Fold {
            domain,
            state_captures,
            continuation,
            ..
        } = operation
        else {
            continue;
        };
        if domain.binders.len() != 1 || !state_captures.is_empty() || continuation.is_some() {
            continue;
        }
        let mut trace = Trace::for_expression(table, PROOF_WORK, MAX_CELLS);
        trace.probe = Some(FoldProbe {
            owner,
            target: operation,
            passes: None,
        });
        let arguments: Vec<Value> = definition
            .inputs()
            .iter()
            .enumerate()
            .map(|(index, ty)| match invocation.input(index) {
                Some(values) => values
                    .iter()
                    .map(|&value| trace.expressions.integer(value))
                    .collect(),
                None => trace
                    .expressions
                    .real_inputs(index, ty.scalar_count() as usize),
            })
            .collect();
        let _ = trace.owner(owner, arguments, Vec::new());
        let Some(probed) = trace.probe.take().and_then(|probe| probe.passes) else {
            continue;
        };
        if probed.observed && !rerun_reads_originals(&probed.passes) {
            continue;
        }
        let mut schedule = levels(probed.binders, &probed.passes);
        schedule.observed = probed.observed;
        if schedule.levels.len() < schedule.binders.len() {
            schedules.insert(ordinal, schedule);
        }
    }
    schedules
}

/// The last pass to write each element, and the passes that read it since.
#[derive(Default)]
struct Dependences {
    last_writer: BTreeMap<(usize, usize), usize>,
    readers: BTreeMap<(usize, usize), Vec<usize>>,
}

impl Dependences {
    /// The first level after every pass this one depends on: the last
    /// writer of each element it reads or writes (data and output
    /// dependences) and each earlier reader of an element it writes (anti).
    fn earliest(&self, pass: usize, access: &PassAccess, level: &[usize]) -> usize {
        let writers = access
            .reads
            .iter()
            .chain(&access.writes)
            .filter_map(|element| self.last_writer.get(element));
        let readers = access
            .writes
            .iter()
            .flat_map(|element| self.readers.get(element).into_iter().flatten())
            .filter(|&&reader| reader != pass);
        writers
            .chain(readers)
            .map(|&earlier| level[earlier] + 1)
            .max()
            .unwrap_or(0)
    }

    fn record(&mut self, pass: usize, access: &PassAccess) {
        for element in &access.reads {
            self.readers.entry(*element).or_default().push(pass);
        }
        for element in &access.writes {
            self.last_writer.insert(*element, pass);
            self.readers.remove(element);
        }
    }
}

/// Order passes so each follows the last earlier writer of every element it
/// reads or writes and every earlier reader of an element it writes.
fn levels(binders: Vec<i64>, passes: &[PassAccess]) -> PassSchedule {
    let mut dependences = Dependences::default();
    let mut level = vec![0usize; passes.len()];
    for (pass, access) in passes.iter().enumerate() {
        level[pass] = dependences.earliest(pass, access, &level);
        dependences.record(pass, access);
    }
    let depth = level.iter().max().map_or(0, |deepest| deepest + 1);
    let mut levels = vec![Vec::new(); depth];
    for (pass, &at) in level.iter().enumerate() {
        levels[at].push(pass);
    }
    PassSchedule {
        binders,
        levels,
        observed: false,
    }
}

/// The carried value and element a probe term names, when it belongs to the
/// pass whose probes start at `base`.
/// No pass reads a carried element that any pass writes: whatever subset of
/// passes ran before, every pass of a rerun reads the values it first read.
fn rerun_reads_originals(passes: &[PassAccess]) -> bool {
    let written: Elements = passes
        .iter()
        .flat_map(|pass| pass.writes.iter().copied())
        .collect();
    passes.iter().all(|pass| pass.reads.is_disjoint(&written))
}

fn own_probe(base: usize, input: usize) -> Option<usize> {
    input.checked_sub(base).filter(|&value| value < PASS_PROBES)
}

impl<'source> Trace<'source> {
    /// Run every pass of the probed fold with fresh probes for its carried
    /// Real elements and record what each pass read and wrote.
    pub(super) fn probe_fold(
        &mut self,
        points: Vec<Vec<i64>>,
        mut carried: Vec<Value>,
        captures: &[Value],
        transition: &'source rumoca_ir_solve::SolveProgramRegion,
    ) -> Option<ProbedPasses> {
        let mut binders = Vec::with_capacity(points.len());
        let mut observed = false;
        let mut passes = Vec::with_capacity(points.len());
        if carried.len() >= PASS_PROBES {
            return None;
        }
        let domain = transition.body().arithmetic().integer_domain();
        for (pass, point) in points.into_iter().enumerate() {
            let [binder] = point.as_slice() else {
                return None;
            };
            if !domain.contains(*binder) {
                return None;
            }
            binders.push(*binder);
            // A pass whose probes would leave the index range withholds the
            // schedule rather than wrap onto another pass's probes.
            let base = pass
                .checked_mul(PASS_PROBES)
                .and_then(|offset| PROBE_BASE.checked_add(offset))
                .filter(|base| base.checked_add(PASS_PROBES).is_some())?;
            let probed = self.probe_values(&carried, base);
            let mut values = probed.clone();
            values.extend_from_slice(captures);
            values.push(vec![self.expressions.integer(*binder)]);
            let checked = self.deferred_len();
            self.stores = Some(Vec::new());
            let next = self.normal(transition, values, Vec::new());
            let stores = self.stores.take().unwrap_or_default();
            let next = next?;
            // An undecided assertion reports through the observer, in pass
            // order: the schedule then needs passes a rerun can repeat.
            if next.len() != probed.len() {
                return None;
            }
            observed |= self.deferred_len() != checked;
            passes.push(self.pass_access(base, &probed, &next, stores)?);
            carried = next;
        }
        Some(ProbedPasses {
            binders,
            passes,
            observed,
        })
    }

    /// The carried values with each non-literal element replaced by a probe.
    fn probe_values(&mut self, carried: &[Value], base: usize) -> Vec<Value> {
        let mut probed = Vec::with_capacity(carried.len());
        for (value, cells) in carried.iter().enumerate() {
            let elements = cells
                .iter()
                .enumerate()
                .map(|(element, &cell)| self.probe_cell(cell, base + value, element))
                .collect();
            probed.push(elements);
        }
        probed
    }

    /// A literal stays itself; any other element becomes its probe term.
    fn probe_cell(&mut self, cell: Cell, input: usize, element: usize) -> Cell {
        if self.expressions.is_literal(cell) {
            return cell;
        }
        self.expressions.input(input, element)
    }

    /// Record the elements of one carried value a pass changed, and their
    /// new terms as roots. A changed Integer or Boolean is read later
    /// without a term, so it refuses the schedule.
    fn changed_elements(
        &self,
        value: usize,
        before: &[Cell],
        after: &[Cell],
        access: &mut PassAccess,
        roots: &mut Vec<Cell>,
    ) -> Option<()> {
        if before.len() != after.len() {
            return None;
        }
        let changed = before
            .iter()
            .zip(after)
            .enumerate()
            .filter(|(_, (old, new))| old != new);
        for (element, (&old, &new)) in changed {
            if self.expressions.is_literal(old) {
                return None;
            }
            access.writes.insert((value, element));
            roots.push(new);
        }
        Some(())
    }

    /// What one pass wrote (changed elements, and elements whose own probe a
    /// store overwrote) and the probes its results reach. A changed Integer
    /// or Boolean, or a result reaching another pass's probe, refuses it.
    fn pass_access(
        &self,
        base: usize,
        probed: &[Value],
        next: &[Value],
        stores: Vec<(Cell, Cell)>,
    ) -> Option<PassAccess> {
        let mut access = PassAccess::default();
        let mut roots: Vec<Cell> = Vec::new();
        for (overwritten, stored) in stores {
            let own = self
                .expressions
                .input_of(overwritten)
                .and_then(|(input, element)| Some((own_probe(base, input)?, element)));
            access.writes.extend(own);
            roots.push(stored);
        }
        for (value, (before, after)) in probed.iter().zip(next).enumerate() {
            self.changed_elements(value, before, after, &mut access, &mut roots)?;
        }
        for (input, element) in self.expressions.reached_inputs(&roots) {
            match own_probe(base, input) {
                Some(value) => {
                    access.reads.insert((value, element));
                }
                None if input >= PROBE_BASE => return None,
                None => {}
            }
        }
        Some(access)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn access(reads: &[(usize, usize)], writes: &[(usize, usize)]) -> PassAccess {
        PassAccess {
            reads: reads.iter().copied().collect(),
            writes: writes.iter().copied().collect(),
        }
    }

    fn levels_of(passes: &[PassAccess]) -> Vec<Vec<usize>> {
        let binders = (1..=passes.len() as i64).collect();
        levels(binders, passes).levels
    }

    #[test]
    fn passes_on_disjoint_elements_share_one_level() {
        let passes = [
            access(&[(0, 0)], &[(0, 0)]),
            access(&[(0, 1)], &[(0, 1)]),
            access(&[(0, 2), (1, 0)], &[(0, 2)]),
        ];
        assert_eq!(levels_of(&passes), vec![vec![0, 1, 2]]);
    }

    #[test]
    fn a_pass_follows_the_writer_of_what_it_reads() {
        let passes = [
            access(&[], &[(0, 0)]),
            access(&[(0, 0)], &[(0, 1)]),
            access(&[(0, 1)], &[(0, 2)]),
            access(&[], &[(0, 3)]),
        ];
        assert_eq!(levels_of(&passes), vec![vec![0, 3], vec![1], vec![2]]);
    }

    #[test]
    fn a_pass_follows_an_earlier_reader_and_writer_of_what_it_writes() {
        // Pass 1 overwrites what pass 0 read (anti); pass 2 overwrites what
        // pass 1 wrote (output).
        let passes = [
            access(&[(0, 0)], &[(0, 1)]),
            access(&[], &[(0, 0)]),
            access(&[], &[(0, 0)]),
        ];
        assert_eq!(levels_of(&passes), vec![vec![0], vec![1], vec![2]]);
    }

    #[test]
    fn a_pass_reading_its_own_write_is_not_ordered_after_itself() {
        let passes = [access(&[(0, 0)], &[(0, 0)]), access(&[(0, 1)], &[(0, 1)])];
        assert_eq!(levels_of(&passes), vec![vec![0, 1]]);
    }

    #[test]
    fn a_rerun_repeats_passes_that_read_only_unwritten_elements() {
        let passes = [
            access(&[(1, 0)], &[(0, 0)]),
            access(&[(1, 0), (1, 1)], &[(0, 1)]),
        ];
        assert!(rerun_reads_originals(&passes));
    }

    #[test]
    fn a_rerun_cannot_repeat_a_pass_that_reads_a_written_element() {
        // A pass reading what it writes itself would read its own result
        // on a rerun, as would a pass reading another pass's write.
        let own = [access(&[(0, 0)], &[(0, 0)])];
        let other = [access(&[], &[(0, 0)]), access(&[(0, 0)], &[(0, 1)])];
        assert!(!rerun_reads_originals(&own));
        assert!(!rerun_reads_originals(&other));
    }
}
