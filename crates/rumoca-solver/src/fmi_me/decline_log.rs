//! Records every compile request an execution backend declines.
//!
//! The runtime prepares its required compiled inventory before admission.
//! Wrapping the backend handle every host hands to the component makes each
//! declined construction request observable in the session's execution receipt.

use std::cell::RefCell;
use std::rc::Rc;

use rumoca_eval_solve as solve_eval;
use rumoca_eval_solve::RowEvalContext;
use rumoca_ir_solve as solve;

use crate::{
    CompiledSolveAssignmentSchedule, CompiledSolveEventTransaction, CompiledSolveExpression,
    CompiledSolveJacobianExpression, CompiledSolveTargetValues, SolveExecutionBackend,
};
use crate::{SimNativeDecline, SimProgramAdoption};

/// The issued programs the receipt reports adoption of.
const COMPLETE: &str = "fmi_derivative_operation";
const KINEMATIC: &str = "fmi_kinematic_derivative";

/// Declined requests and issued-program adoption, shared by every clone of
/// one backend handle.
#[derive(Clone, Default)]
pub(super) struct DeclineLog {
    declines: Rc<RefCell<Vec<SimNativeDecline>>>,
    programs: Rc<RefCell<Vec<SimProgramAdoption>>>,
}

thread_local! {
    static THREAD_DECLINES: RefCell<Vec<SimNativeDecline>> = const { RefCell::new(Vec::new()) };
}

/// Take the compile requests every execution backend declined on this thread
/// since the last take. A run that fails before it has a session, and so has
/// no execution receipt, still reports them this way.
#[must_use]
pub fn take_native_declines() -> Vec<SimNativeDecline> {
    THREAD_DECLINES.take()
}

fn tally(declines: &mut Vec<SimNativeDecline>, program: &str, reason: &str) {
    match declines
        .iter_mut()
        .find(|entry| entry.program == program && entry.reason == reason)
    {
        Some(entry) => entry.count += 1,
        None => declines.push(SimNativeDecline {
            program: program.to_owned(),
            reason: reason.to_owned(),
            count: 1,
        }),
    }
}

impl DeclineLog {
    pub(super) fn snapshot(&self) -> Vec<SimNativeDecline> {
        self.declines.borrow().clone()
    }

    pub(super) fn programs(&self) -> Vec<SimProgramAdoption> {
        self.programs.borrow().clone()
    }

    fn record(&self, program: &str, reason: &str) {
        tally(&mut self.declines.borrow_mut(), program, reason);
        THREAD_DECLINES.with_borrow_mut(|declines| tally(declines, program, reason));
    }

    /// Record whether `program` is bound, replacing an earlier record of it:
    /// the last preparation of a runtime is the one the session runs.
    fn adopt(&self, program: &str, outcome: Result<(), String>) {
        let mut programs = self.programs.borrow_mut();
        programs.retain(|entry| entry.program != program);
        programs.push(SimProgramAdoption {
            program: program.to_owned(),
            bound: outcome.is_ok(),
            reason: outcome.err(),
        });
    }

    fn observe<T, E: std::fmt::Display>(
        &self,
        program: &str,
        result: Result<T, E>,
    ) -> Result<T, E> {
        if let Err(reason) = &result {
            self.record(program, &reason.to_string());
        }
        result
    }

    /// [`Self::observe`] for a compact compute block. A block that holds a
    /// tensor node and comes back with no compiled code fell back to the scalar
    /// path, so that is recorded too: otherwise a block whose every node the
    /// backend refuses would expand per scalar row with nothing in the receipt.
    fn observe_compact<T, E: std::fmt::Display>(
        &self,
        program: &str,
        block: &solve::ComputeBlock,
        result: Result<Option<T>, E>,
    ) -> Result<Option<T>, E> {
        let has_tensor = block.nodes.iter().any(|node| {
            matches!(
                node,
                solve::ComputeNode::Map { .. } | solve::ComputeNode::AffineStencil { .. }
            )
        });
        if has_tensor && matches!(result, Ok(None)) {
            self.record(program, COMPACT_FALLBACK);
        }
        self.observe(program, result)
    }
}

/// The decline recorded when a compact block's tensor nodes all fell back.
const COMPACT_FALLBACK: &str =
    "no tensor node of the compact block is a native kernel; it runs per scalar row";

/// The backend a host supplied, with its declines recorded.
pub(super) struct RecordingBackend {
    inner: Rc<dyn SolveExecutionBackend>,
    log: DeclineLog,
}

impl RecordingBackend {
    pub(super) fn new(inner: Rc<dyn SolveExecutionBackend>, log: DeclineLog) -> Self {
        Self { inner, log }
    }
}

impl SolveExecutionBackend for RecordingBackend {
    fn compile_fmi_derivative_operation(
        &self,
        root: solve::RetainedAssertionRoot,
    ) -> Result<Option<Rc<dyn crate::CompiledSolveDerivativeOperation>>, String> {
        let result = self.log.observe(
            "fmi_derivative_operation",
            self.inner.compile_fmi_derivative_operation(root.clone()),
        );
        if !self.inner.binds_issued_operations() {
            return result;
        }
        match &result {
            Ok(Some(operation)) => {
                self.log.adopt(COMPLETE, Ok(()));
                self.log.adopt(KINEMATIC, operation.kinematic_entry());
            }
            Ok(None) => {
                // Solve IR's own refusal names why, when it issues none.
                let reason = root
                    .try_derivative_operation()
                    .map_err(|error| error.to_string())
                    .and_then(|source| {
                        source
                            .try_causal_operation()
                            .map(|_| ())
                            .map_err(|error| error.to_string())
                    })
                    .err()
                    .unwrap_or_else(|| "the execution backend binds no complete operation".into());
                self.log.adopt(COMPLETE, Err(reason.clone()));
                self.log.adopt(KINEMATIC, Err(reason));
            }
            Err(_) => {}
        }
        result
    }

    fn compile_model_state_jacobian(
        &self,
        source: solve::SolveExecutionSource,
    ) -> Result<crate::ModelStateJacobianPreparation, String> {
        let result = self.inner.compile_model_state_jacobian(source)?;
        if let crate::ModelStateJacobianPreparation::Unsupported { reason } = &result {
            self.log.record("model_state_jacobian", reason);
        }
        Ok(result)
    }

    fn validate_model_context(&self, model: &solve::SolveModel) -> Result<(), String> {
        self.inner.validate_model_context(model)
    }

    fn finish_preparation(&self) {
        self.inner.finish_preparation();
    }

    fn selects_programs(&self) -> bool {
        self.inner.selects_programs()
    }

    fn compile_target_values(
        &self,
        plan: &solve_eval::PreparedTargetValuePlan,
        context: RowEvalContext<'_>,
    ) -> Result<Rc<dyn CompiledSolveTargetValues>, String> {
        self.log.observe(
            "target_values",
            self.inner.compile_target_values(plan, context),
        )
    }

    fn pure_call_execution(&self) -> Option<&dyn solve_eval::PureCallExecution> {
        self.inner.pure_call_execution()
    }

    fn compile_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        self.log
            .observe("expression", self.inner.compile_expression(block))
    }

    fn compile_expression_batch(
        &self,
        block: solve::ScalarProgramBlock,
    ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, crate::CompileRefusal> {
        self.log.observe(
            "expression_batch",
            self.inner.compile_expression_batch(block),
        )
    }

    fn compile_event_observation(
        &self,
        program: solve::RetainedEventProgram,
    ) -> Result<Rc<dyn crate::CompiledSolveEventObservation>, String> {
        self.log.observe(
            "event_observation",
            self.inner.compile_event_observation(program),
        )
    }

    fn compile_selectable_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        self.log.observe(
            "selectable_expression",
            self.inner.compile_selectable_expression(block),
        )
    }

    fn compile_jacobian_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveJacobianExpression>, crate::CompileRefusal> {
        self.log.observe(
            "jacobian_expression",
            self.inner.compile_jacobian_expression(block),
        )
    }

    fn compile_compute_jacobian_expression(
        &self,
        block: &solve::ComputeBlock,
    ) -> Result<Option<Rc<dyn CompiledSolveJacobianExpression>>, String> {
        self.log.observe_compact(
            "compute_jacobian_expression",
            block,
            self.inner.compile_compute_jacobian_expression(block),
        )
    }

    fn compile_compute_expression(
        &self,
        block: &solve::ComputeBlock,
    ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, String> {
        self.log.observe_compact(
            "compute_expression",
            block,
            self.inner.compile_compute_expression(block),
        )
    }

    fn compile_assignment_schedule(
        &self,
        source: &solve::ComputeBlock,
        owners: &solve::ContinuousRefreshOwners,
        schedule: &solve::ExactRefreshAssignmentSchedule,
    ) -> Result<Rc<dyn CompiledSolveAssignmentSchedule>, String> {
        self.log.observe(
            "assignment_schedule",
            self.inner
                .compile_assignment_schedule(source, owners, schedule),
        )
    }

    fn compile_assignment_schedules(
        &self,
        source: &solve::ComputeBlock,
        owners: &solve::ContinuousRefreshOwners,
        schedules: &[solve::ExactRefreshAssignmentSchedule],
    ) -> Result<Vec<Rc<dyn CompiledSolveAssignmentSchedule>>, String> {
        self.log.observe(
            "assignment_schedule",
            self.inner
                .compile_assignment_schedules(source, owners, schedules),
        )
    }

    fn compile_issued_assignment_rows(
        &self,
        rows: &solve::IssuedAssignmentRows,
    ) -> Result<Rc<dyn CompiledSolveAssignmentSchedule>, String> {
        self.log.observe(
            "issued_assignment_rows",
            self.inner.compile_issued_assignment_rows(rows),
        )
    }

    fn compile_event_transaction(
        &self,
        program: &solve::EventTransactionProgram,
    ) -> Result<Rc<dyn CompiledSolveEventTransaction>, String> {
        self.log.observe(
            "event_transaction",
            self.inner.compile_event_transaction(program),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct NoModelJacobian;

    impl SolveExecutionBackend for NoModelJacobian {
        fn compile_expression(
            &self,
            _: &solve::ScalarProgramBlock,
        ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
            Err("no expression compiler".into())
        }

        fn compile_expression_batch(
            &self,
            _: solve::ScalarProgramBlock,
        ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, crate::CompileRefusal> {
            Err("no expression batch compiler".into())
        }
    }

    #[test]
    fn unsupported_model_jacobian_is_visible_in_the_component_decline_log() {
        let log = DeclineLog::default();
        let backend = RecordingBackend::new(Rc::new(NoModelJacobian), log.clone());
        let source = solve::SolveExecutionSource::new(solve::SolveModel::default()).unwrap();
        assert!(matches!(
            backend.compile_model_state_jacobian(source).unwrap(),
            crate::ModelStateJacobianPreparation::Unsupported { .. }
        ));
        let entries = log.snapshot();
        assert_eq!(entries.len(), 1);
        assert_eq!(entries[0].program, "model_state_jacobian");
        assert!(
            entries[0]
                .reason
                .contains("no prepared model state Jacobian")
        );
    }

    #[test]
    fn an_expression_decline_is_reported_under_its_own_program() {
        let log = DeclineLog::default();
        let backend = RecordingBackend::new(Rc::new(NoModelJacobian), log.clone());
        let error = match backend.compile_expression(&solve::ScalarProgramBlock::default()) {
            Ok(_) => panic!("the backend has no expression compiler"),
            Err(error) => error,
        };
        assert_eq!(error.to_string(), "no expression compiler");
        assert_eq!(
            log.snapshot(),
            vec![SimNativeDecline {
                program: "expression".into(),
                reason: "no expression compiler".into(),
                count: 1,
            }]
        );
    }

    #[test]
    fn expression_batches_reach_the_inner_backend() {
        let log = DeclineLog::default();
        let backend = RecordingBackend::new(Rc::new(NoModelJacobian), log.clone());
        assert!(
            backend
                .compile_expression_batch(solve::ScalarProgramBlock::default())
                .is_err()
        );
        assert_eq!(log.snapshot()[0].program, "expression_batch");
    }

    fn map_block() -> solve::ComputeBlock {
        let domain = rumoca_core::StructuredIndexDomain {
            binders: vec![rumoca_core::StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: 3,
                step: 1,
            }],
        };
        solve::ComputeBlock {
            nodes: vec![solve::ComputeNode::Map {
                output_map: solve::TensorOutputMap::dense_contiguous(0, &domain).unwrap(),
                domain,
                base_ops: vec![
                    solve::LinearOp::LoadY { dst: 0, index: 0 },
                    solve::LinearOp::StoreOutput { src: 0 },
                ],
                load_strides: vec![solve::AffineStencilLoadStride {
                    op_position: 0,
                    terms: vec![solve::AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: 1,
                    }],
                }],
                const_strides: Vec::new(),
                metadata: solve::TensorNodeMetadata::default(),
                span: rumoca_core::Span::DUMMY,
            }],
        }
    }

    /// A compact block whose tensor nodes the backend gives no native kernel
    /// runs per scalar row; that is recorded, for the directional and the
    /// primal block alike. A block with no tensor node has no compact form to
    /// lose, so nothing is recorded for it.
    #[test]
    fn a_compact_block_without_a_kernel_is_recorded_as_a_fallback() {
        let log = DeclineLog::default();
        let backend = RecordingBackend::new(Rc::new(NoModelJacobian), log.clone());
        assert!(
            backend
                .compile_compute_jacobian_expression(&map_block())
                .unwrap()
                .is_none()
        );
        assert!(
            backend
                .compile_compute_expression(&map_block())
                .unwrap()
                .is_none()
        );
        assert!(
            backend
                .compile_compute_jacobian_expression(&solve::ComputeBlock::default())
                .unwrap()
                .is_none()
        );
        assert_eq!(
            log.snapshot(),
            vec![
                SimNativeDecline {
                    program: "compute_jacobian_expression".into(),
                    reason: COMPACT_FALLBACK.into(),
                    count: 1,
                },
                SimNativeDecline {
                    program: "compute_expression".into(),
                    reason: COMPACT_FALLBACK.into(),
                    count: 1,
                },
            ]
        );
    }

    #[test]
    fn a_declined_request_is_recorded_once_per_reason_with_a_count() {
        let log = DeclineLog::default();
        let declined: Result<(), String> = Err("no compact form".into());
        assert!(log.observe("expression", declined.clone()).is_err());
        assert!(log.observe("expression", declined).is_err());
        assert!(log.observe::<(), String>("expression", Ok(())).is_ok());
        assert!(
            log.observe::<(), String>("event_transaction", Err("other".into()))
                .is_err()
        );
        assert_eq!(
            log.snapshot(),
            vec![
                SimNativeDecline {
                    program: "expression".into(),
                    reason: "no compact form".into(),
                    count: 2,
                },
                SimNativeDecline {
                    program: "event_transaction".into(),
                    reason: "other".into(),
                    count: 1,
                },
            ]
        );
    }

    #[test]
    fn a_thread_reports_the_declines_of_every_backend_until_they_are_taken() {
        drop(take_native_declines());
        for reason in ["first", "second", "first"] {
            let log = DeclineLog::default();
            assert!(
                log.observe::<(), String>("expression", Err(reason.into()))
                    .is_err()
            );
        }
        let taken = take_native_declines();
        let counts = taken
            .iter()
            .map(|decline| (decline.reason.as_str(), decline.count));
        assert_eq!(counts.collect::<Vec<_>>(), [("first", 2), ("second", 1)]);
        assert!(take_native_declines().is_empty());
    }
}
