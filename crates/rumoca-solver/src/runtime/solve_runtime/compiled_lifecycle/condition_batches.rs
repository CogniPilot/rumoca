//! Issue one private call for scalar rows sharing the same event snapshot.
use super::root_batches::NumericBatch;
use super::*;

#[derive(Clone)]
pub(in crate::runtime::solve_runtime) struct DiscreteBatch(NumericBatch);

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
        // Only this mode is admitted by every filter that advances buffers.
        if rows
            .clone()
            .any(|row| discrete.pre_modes[row] != solve::DiscreteEventPreMode::FollowCurrent)
        {
            return Ok(None);
        }
        Self::from_rows(discrete, rhs, rows, code, backend)
    }

    fn from_rows(
        discrete: &solve::DiscreteSolveSystem,
        rhs: &PreparedScalarProgramBlock,
        rows: impl Iterator<Item = usize>,
        code: &CompiledPrograms,
        backend: &dyn SolveExecutionBackend,
    ) -> Result<Option<Self>, EvalSolveError> {
        let mut groups: Vec<(usize, Vec<(usize, usize)>)> = Vec::new();
        for row in rows {
            let Some((program, offset)) = rhs.row_output_position(row) else {
                return Ok(None);
            };
            // Match row traversal, including repeated owners that are not
            // consecutive, so the first checked fault stays in source order.
            match groups.last_mut() {
                Some((last, selected)) if *last == program => selected.push((row, offset)),
                _ => groups.push((program, vec![(row, offset)])),
            }
        }
        if groups.len() < 2 {
            return Ok(None);
        }
        let groups = groups
            .into_iter()
            .map(|(program, selected)| (program, selected.into_boxed_slice()))
            .collect::<Vec<_>>();
        NumericBatch::prepare(&groups, &discrete.rhs, code.whole.as_deref(), backend)
            .map(|batch| batch.map(Self))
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
        self.0.for_each_value(
            RowEvalPoint { p: params, ..point },
            view.model.external_tables.as_slice(),
            |row, value| writes.push((view.model.problem.discrete.update_targets[row], value)),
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
        let follows =
            |&row: &usize| discrete.pre_modes[row] == solve::DiscreteEventPreMode::FollowCurrent;
        let all_follow = rows.clone().all(|row| follows(&row));
        let all = DiscreteBatch::from_rows(discrete, rhs, rows.clone(), code, backend)?;
        let following = if all_follow {
            None
        } else {
            DiscreteBatch::from_rows(discrete, rhs, rows.filter(follows), code, backend)?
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
    use super::*;
    use std::cell::Cell;

    #[derive(Default)]
    struct Backend {
        batch_order: RefCell<Vec<rumoca_core::Span>>,
        calls: Rc<Cell<usize>>,
        fault: Option<rumoca_core::Span>,
    }

    struct Batch {
        calls: Rc<Cell<usize>>,
        fault: Option<rumoca_core::Span>,
        code: Rc<dyn CompiledSolveExpression>,
    }

    impl SolveExecutionBackend for Backend {
        fn compile_expression(
            &self,
            block: &solve::ScalarProgramBlock,
        ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
            super::super::super::test_kernels::expression(block).map_err(Into::into)
        }

        fn compile_jacobian_expression(
            &self,
            block: &solve::ScalarProgramBlock,
        ) -> Result<Rc<dyn CompiledSolveJacobianExpression>, crate::CompileRefusal> {
            super::super::super::test_kernels::jacobian(block).map_err(Into::into)
        }

        fn compile_expression_batch(
            &self,
            block: solve::ScalarProgramBlock,
        ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, crate::CompileRefusal> {
            self.batch_order.replace(block.program_spans().to_vec());
            Ok(Some(Rc::new(Batch {
                calls: self.calls.clone(),
                fault: self.fault,
                code: self.compile_expression(&block)?,
            })))
        }
    }

    impl CompiledSolveExpression for Batch {
        fn call(
            &self,
            y: &[f64],
            p: &[f64],
            t: f64,
            tables: &[rumoca_core::ExternalTableData],
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            self.calls.set(self.calls.get() + 1);
            if let Some(span) = self.fault {
                out[0] = 91.0;
                return Err(RuntimeSolveError::SourceFault {
                    message: "second condition faulted".into(),
                    span: Some(span),
                });
            }
            self.code.call(y, p, t, tables, out)
        }
    }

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
