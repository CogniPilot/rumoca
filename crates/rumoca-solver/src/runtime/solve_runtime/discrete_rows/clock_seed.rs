//! Work-coordinate coverage for an ordered guarded clock partition.

use super::{RuntimeSolveError, resize_runtime_values, solve};

#[derive(Clone)]
pub(in crate::runtime::solve_runtime) struct ClockSeedPlan {
    extent: (usize, usize),
    clocks: Box<[(solve::PeriodicClockId, Coordinates)]>,
}

#[derive(Clone, Default)]
struct Coordinates {
    y: solve::IndexIntervals,
    p: solve::IndexIntervals,
}

impl Coordinates {
    fn from_program(owner: &solve::GuardedAssignmentProgram) -> Option<Self> {
        let span = Some(owner.span());
        let mut y =
            solve::StructuralPattern::derive_execution_y_dependency_ranges(owner.program(), span)
                .ok()?
                .as_ref()
                .clone();
        let mut p =
            solve::StructuralPattern::derive_execution_p_dependency_ranges(owner.program(), span)
                .ok()?
                .as_ref()
                .clone();
        for target in owner.target_ranges() {
            let (coordinate, index) = match target.base() {
                solve::ScalarSlot::Y { index, .. } => (&mut y, index),
                solve::ScalarSlot::P { index, .. } => (&mut p, index),
                _ => return None,
            };
            *coordinate = coordinate.union(&solve::IndexIntervals::range(
                index,
                index.checked_add(target.count())?,
            ));
        }
        Some(Self { y, p })
    }

    fn include(&mut self, source: &Self) {
        self.y = self.y.union(&source.y);
        self.p = self.p.union(&source.p);
    }

    fn fits(&self, extent: (usize, usize)) -> bool {
        self.y
            .intervals()
            .last()
            .is_none_or(|span| *span.end() < extent.0)
            && self
                .p
                .intervals()
                .last()
                .is_none_or(|span| *span.end() < extent.1)
    }
}

impl ClockSeedPlan {
    pub(in crate::runtime::solve_runtime) fn prepare(
        problem: &solve::SolveProblem,
    ) -> Option<Self> {
        let discrete = &problem.discrete;
        let extent = (problem.layout.y_scalars(), problem.layout.p_scalars());
        let mut clocks = vec![None; problem.clocks.periodic_event_schedules.len()];
        for step in &discrete.clock_partition_order {
            let solve::ClockPartitionStep::GuardedAssignment { program_index } = *step else {
                return None;
            };
            let owner = discrete.guarded_assignments.get(program_index)?;
            let footprint = Coordinates::from_program(owner)?;
            if owner.clock_owners().is_empty() || !footprint.fits(extent) {
                return None;
            }
            for &clock in owner.clock_owners() {
                let (_, ranges) = clocks
                    .get_mut(clock.index())?
                    .get_or_insert_with(|| (clock, Coordinates::default()));
                ranges.include(&footprint);
            }
        }
        let clocks: Box<[_]> = clocks.into_iter().flatten().collect();
        (!clocks.is_empty()).then_some(Self { extent, clocks })
    }

    pub(super) fn matches_extent(&self, y: &[f64], p: &[f64]) -> bool {
        self.extent == (y.len(), p.len())
    }

    pub(super) fn copy_at(
        &self,
        (source_y, source_p): (&[f64], &[f64]),
        (work_y, work_p): (&mut Vec<f64>, &mut Vec<f64>),
        mut active: impl FnMut(solve::PeriodicClockId) -> Result<bool, RuntimeSolveError>,
    ) -> Result<(), RuntimeSolveError> {
        resize_runtime_values(work_y, source_y.len(), 0.0, "clock partition work y")?;
        resize_runtime_values(work_p, source_p.len(), 0.0, "clock partition work p")?;
        // All reads, including guards and discarded checked operations, are
        // covered before any producer runs. Writes still publish in issued
        // order and can replace an entry value before a later producer reads it.
        for (clock, coordinates) in &self.clocks {
            if !active(*clock)? {
                continue;
            }
            for range in coordinates.y.intervals() {
                work_y[range.clone()].copy_from_slice(&source_y[range]);
            }
            for range in coordinates.p.intervals() {
                work_p[range.clone()].copy_from_slice(&source_p[range]);
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn seed_covers_reads_and_writes_of_the_active_clock() {
        let schedule = |period| {
            solve::PeriodicEventSchedule::new(
                rumoca_core::ClockLattice::from_seconds(period, 0.0).unwrap(),
            )
            .unwrap()
        };
        let clocks = solve::SolveClockPartition {
            periodic_event_schedules: vec![schedule(0.1), schedule(0.2)],
            activation_parameter_indices: vec![2, 3],
        };
        let first = clocks.periodic_clock_id(0).unwrap();
        let second = clocks.periodic_clock_id(1).unwrap();
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("ClockSeed.mo"),
            0,
            10,
        );
        let owner = |clock, parameter, target| {
            solve::GuardedAssignmentProgram::checked(
                vec![
                    solve::LinearOp::LoadP {
                        dst: 0,
                        index: parameter,
                    },
                    solve::LinearOp::StoreOutput { src: 0 },
                ],
                span.require_provenance("clock seed test").unwrap(),
                [(solve::scalar_slot_y(target), 1)],
                solve::DiscreteRowRole::Equation,
                solve::DiscreteEventPreMode::EventEntry,
                false,
                solve::IntegratorHistoryEffect::Preserve,
                vec![clock],
            )
            .unwrap()
        };
        let problem = solve::SolveProblem {
            clocks,
            layout: solve::VarLayout::from_parts(Default::default(), 3, 4),
            discrete: solve::DiscreteSolveSystem {
                guarded_assignments: vec![owner(first, 0, 1), owner(second, 1, 2)],
                clock_partition_order: (0..2)
                    .map(
                        |program_index| solve::ClockPartitionStep::GuardedAssignment {
                            program_index,
                        },
                    )
                    .collect(),
                ..Default::default()
            },
            ..Default::default()
        };
        let plan = ClockSeedPlan::prepare(&problem).unwrap();
        let mut y = vec![99.0; 3];
        let mut p = vec![99.0; 4];
        for (active, expected_y, expected_p) in [
            (first, [99.0, -0.0, 99.0], [4.0, 99.0, 99.0, 99.0]),
            (second, [99.0, -0.0, 3.0], [4.0, 5.0, 99.0, 99.0]),
        ] {
            plan.copy_at(
                (&[1.0, -0.0, 3.0], &[4.0, 5.0, 6.0, 7.0]),
                (&mut y, &mut p),
                |clock| Ok(clock == active),
            )
            .unwrap();
            assert_eq!(
                y.iter().map(|value| value.to_bits()).collect::<Vec<_>>(),
                expected_y.map(f64::to_bits)
            );
            assert_eq!(p, expected_p);
        }
    }
}
