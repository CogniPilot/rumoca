//! Issue one private call for ordered writes sharing the same event snapshot.
use super::root_batches::NumericBatch;
use super::*;

#[derive(Clone)]
pub(in crate::runtime::solve_runtime) struct DiscreteBatch {
    batch: NumericBatch,
    targets: Box<[solve::ScalarSlot]>,
}

#[derive(Clone, Copy)]
struct Write {
    program: usize,
    offset: usize,
    target: solve::ScalarSlot,
    pre: solve::DiscreteEventPreMode,
}

impl Write {
    fn scalar(
        discrete: &solve::DiscreteSolveSystem,
        rhs: &PreparedScalarProgramBlock,
        row: usize,
    ) -> Option<Self> {
        let (program, offset) = rhs.row_output_position(row)?;
        Some(Self {
            program,
            offset,
            target: discrete.update_targets[row],
            pre: discrete.pre_modes[row],
        })
    }

    fn follows(&self) -> bool {
        self.pre == solve::DiscreteEventPreMode::FollowCurrent
    }
}

impl DiscreteBatch {
    pub(super) fn prepare(
        model: &solve::SolveModel,
        rhs: &PreparedScalarProgramBlock,
        coverage: &PreparedEventTransactionCoverage,
        code: &CompiledPrograms,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Option<Self>, EvalSolveError> {
        let discrete = &model.problem.discrete;
        let rows = (0..discrete.rhs.len()).filter(|&row| {
            !coverage.discrete_rows[row]
                && discrete_rows::advances_between_passes(
                    discrete.row_roles[row],
                    discrete.clock_owners[row],
                )
        });
        let Some(writes) = rows
            .map(|row| Write::scalar(discrete, rhs, row))
            .collect::<Option<Vec<_>>>()
        else {
            return Ok(None);
        };
        // Only this mode is admitted by every filter that advances buffers.
        if !writes.iter().all(Write::follows) {
            return Ok(None);
        }
        Self::from_rows(rhs, writes, code, backend)
    }

    fn from_rows(
        rhs: &PreparedScalarProgramBlock,
        writes: impl IntoIterator<Item = Write>,
        code: &CompiledPrograms,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Option<Self>, EvalSolveError> {
        let mut groups: Vec<(usize, Vec<(usize, usize)>)> = Vec::new();
        let mut targets = Vec::new();
        for write in writes {
            let selected = (targets.len(), write.offset);
            targets.push(write.target);
            // Preserve visitation order even when the same owner recurs.
            match groups.last_mut() {
                Some((last, group)) if *last == write.program => group.push(selected),
                _ => groups.push((write.program, vec![selected])),
            }
        }
        if groups.len() < 2 {
            return Ok(None);
        }
        let groups = groups
            .into_iter()
            .map(|(program, selected)| (program, selected.into_boxed_slice()))
            .collect::<Vec<_>>();
        let batch = NumericBatch::prepare(&groups, rhs.block(), code.whole.as_deref(), backend)?;
        Ok(batch.map(|batch| Self {
            batch,
            targets: targets.into(),
        }))
    }

    pub(in crate::runtime::solve_runtime) fn evaluate(
        &self,
        view: &ScalarExecutionView<'_>,
        snapshot: &event_update::DiscretePreSnapshot<'_>,
        point: RowEvalPoint<'_>,
        cache: &mut event_update::EventEvalParamCache,
        writes: &mut Vec<(solve::ScalarSlot, f64)>,
    ) -> Result<(), RuntimeSolveError> {
        if !snapshot
            .row_filter
            .accepts(crate::EventPreMode::FollowCurrent, false)
        {
            return Ok(());
        }
        let params = event_update::overridden_event_params(
            &mut cache.overridden,
            &view.model.problem.events.root_relation_memory_targets,
            snapshot.root_relation_overrides,
            point.p,
        )?;
        self.batch.for_each_value(
            RowEvalPoint { p: params, ..point },
            view.model.external_tables.as_slice(),
            |row, value| writes.push((self.targets[row], value)),
        )
    }
}

/// Unclocked scalar equations settle simultaneously from pass entry. The
/// right limit can admit only the rows following the current iterate.
#[derive(Clone, Default)]
pub(in crate::runtime::solve_runtime) struct SettleBatches {
    all: Option<DiscreteBatch>,
    following: Option<DiscreteBatch>,
    all_follow: bool,
}

impl SettleBatches {
    pub(super) fn prepare(
        model: &solve::SolveModel,
        rhs: &PreparedScalarProgramBlock,
        coverage: &PreparedEventTransactionCoverage,
        code: &CompiledPrograms,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Self, EvalSolveError> {
        let discrete = &model.problem.discrete;
        // A clock without an issued partition still needs per-row tick checks.
        if discrete.clock_partition_order.is_empty()
            && discrete.clock_owners.iter().any(Option::is_some)
        {
            return Ok(Self::default());
        }
        let rows = (0..discrete.rhs.len()).filter(|&row| {
            !coverage.discrete_rows[row]
                && discrete.clock_owners[row].is_none()
                && !discrete_rows::advances_between_passes(discrete.row_roles[row], None)
        });
        let Some(writes) = rows
            .map(|row| Write::scalar(discrete, rhs, row))
            .collect::<Option<Vec<_>>>()
        else {
            return Ok(Self::default());
        };
        Self::from_writes(rhs, writes, code, backend)
    }

    pub(super) fn structured(
        discrete: &solve::DiscreteSolveSystem,
        structured: &PreparedStructuredDiscreteRows,
        coverage: &PreparedEventTransactionCoverage,
        code: &CompiledPrograms,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Self, EvalSolveError> {
        let mut writes = Vec::new();
        for row in structured.rows() {
            if coverage.structured_updates[row.update_index]
                || discrete_rows::advances_between_passes(row.role, row.clock_owner)
            {
                continue;
            }
            if row.clock_owner.is_some() && discrete.clock_partition_order.is_empty() {
                return Ok(Self::default());
            }
            if row.clock_owner.is_some() {
                continue;
            }
            // The adapter already resolved each source lane to exactly one
            // single-output program, in assignment order.
            writes.push(Write {
                program: row.source_row,
                offset: 0,
                target: row.target,
                pre: row.pre_mode,
            });
        }
        Self::from_writes(&structured.rhs, writes, code, backend)
    }

    fn from_writes(
        rhs: &PreparedScalarProgramBlock,
        writes: Vec<Write>,
        code: &CompiledPrograms,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Self, EvalSolveError> {
        let all_follow = writes.iter().all(Write::follows);
        let all = DiscreteBatch::from_rows(rhs, writes.iter().copied(), code, backend)?;
        let following = if all_follow {
            None
        } else {
            DiscreteBatch::from_rows(
                rhs,
                writes.into_iter().filter(Write::follows),
                code,
                backend,
            )?
        };
        Ok(Self {
            all,
            following,
            all_follow,
        })
    }

    pub(in crate::runtime::solve_runtime) fn select(
        &self,
        filter: event_update::EventUpdateRowFilter,
    ) -> Option<&DiscreteBatch> {
        use event_update::EventUpdateRowFilter as Filter;
        match filter {
            Filter::Hold => None,
            Filter::FollowCurrentOnly if !self.all_follow => self.following.as_ref(),
            _ => self.all.as_ref(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::super::test_kernels::event_batches::EventBatchBackend as Backend;
    use super::*;

    fn swapping_rows() -> (solve::SolveModel, [rumoca_core::Span; 2]) {
        let spans = ["second.mo", "first.mo"].map(|name| {
            rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name(name), 1, 2)
        });
        let programs = [0, 1].map(|index| {
            vec![
                solve::LinearOp::LoadP { dst: 0, index },
                solve::LinearOp::StoreOutput { src: 0 },
            ]
        });
        let mut model = solve::SolveModel::default();
        model.problem.solve_layout.parameter_count = 2;
        model.problem.solve_layout.compiled_parameter_len = 2;
        model.parameters = vec![0.0, 1.0].into();
        model.problem.events.condition_memory_parameter_indices = vec![0, 1];
        model.problem.discrete = solve::DiscreteSolveSystem {
            rhs: solve::ScalarProgramBlock::with_output_indices(
                programs.into(),
                spans.into(),
                vec![1, 0],
            )
            .unwrap(),
            update_targets: vec![solve::scalar_slot_p(0), solve::scalar_slot_p(1)],
            row_roles: vec![solve::DiscreteRowRole::ConditionMemory; 2],
            pre_modes: vec![solve::DiscreteEventPreMode::FollowCurrent; 2],
            observation_refresh: vec![false; 2],
            integrator_history_effects: vec![solve::IntegratorHistoryEffect::Preserve; 2],
            clock_owners: vec![None; 2],
            ..Default::default()
        };
        (model, spans)
    }

    #[test]
    fn condition_batch_uses_row_order_and_publishes_only_on_success() {
        let (model, spans) = swapping_rows();
        for fault in [None, Some(spans[0])] {
            let backend = Rc::new(Backend {
                fault,
                ..Default::default()
            });
            let runtime = SolveRuntime::new_fixture_with_backend(&model, backend.clone()).unwrap();
            assert_eq!(*backend.batch_order.borrow(), [spans[1], spans[0]]);
            let scalar = runtime.scalar_execution().unwrap();
            let mut params = [0.0, 1.0];
            let mut snapshot = event_update::DiscretePreSnapshot {
                row_filter: EventUpdateRowFilter::Hold,
                root_relation_overrides: &[],
                event_iteration: 1,
            };
            assert!(
                !scalar
                    .advance_condition_memory(&snapshot, &mut [], &mut params, 0.0)
                    .unwrap()
            );
            assert_eq!(backend.calls.get(), 0);
            snapshot.row_filter = EventUpdateRowFilter::FollowCurrentOnly;
            let result = scalar.advance_condition_memory(&snapshot, &mut [], &mut params, 1.0);
            if let Some(span) = fault {
                assert_eq!(result.unwrap_err().source_span(), Some(span));
                assert_eq!(params, [0.0, 1.0]);
            } else {
                assert!(result.unwrap());
                assert_eq!(params, [1.0, 0.0]);
            }
            assert_eq!(backend.calls.get(), 1);
        }
    }

    #[test]
    fn settle_batches_keep_source_placement_and_follow_the_entry_filter() {
        let (mut model, spans) = swapping_rows();
        model
            .problem
            .events
            .condition_memory_parameter_indices
            .clear();
        model
            .problem
            .discrete
            .row_roles
            .fill(solve::DiscreteRowRole::Equation);
        model.problem.discrete.pre_modes[0] = solve::DiscreteEventPreMode::Fixed;
        let backend = Rc::new(Backend::default());
        let runtime = SolveRuntime::new_fixture_with_backend(&model, backend.clone()).unwrap();
        let scalar = runtime.scalar_execution().unwrap();
        let settle = &scalar.scalar.lifecycle().unwrap().settle;
        assert!(settle.select(EventUpdateRowFilter::Hold).is_none());
        // The sole following row retains its individual program entry.
        assert!(
            settle
                .select(EventUpdateRowFilter::FollowCurrentOnly)
                .is_none()
        );
        for row_filter in [EventUpdateRowFilter::All, EventUpdateRowFilter::UnownedOnly] {
            let mut writes = Vec::new();
            let snapshot = event_update::DiscretePreSnapshot {
                row_filter,
                root_relation_overrides: &[],
                event_iteration: 1,
            };
            settle
                .select(row_filter)
                .unwrap()
                .evaluate(
                    &scalar,
                    &snapshot,
                    RowEvalPoint {
                        y: &[],
                        p: &[3.0, 7.0],
                        t: 0.0,
                    },
                    &mut event_update::EventEvalParamCache::default(),
                    &mut writes,
                )
                .unwrap();
            assert_eq!(
                writes,
                [
                    (solve::scalar_slot_p(0), 7.0),
                    (solve::scalar_slot_p(1), 3.0)
                ]
            );
        }
        assert_eq!(*backend.batch_order.borrow(), [spans[1], spans[0]]);
        assert_eq!(backend.calls.get(), 2);
    }
}
