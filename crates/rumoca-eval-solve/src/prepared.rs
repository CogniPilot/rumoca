//! Prepared Solve-IR evaluation and tensor-node orchestration.

// SPEC_0021 file-size exception - split plan: extract tensor-node orchestration into prepared/tensor_nodes.rs, leaving prepared row evaluation and its module facade here; tracked as RDD2/GALEC cleanup debt (SPEC_0021 follow-up).

#[cfg(test)]
mod additive_assignment_tests;
mod affine_eval;
mod assignment_shape;
#[cfg(test)]
mod assignment_shape_tests;
#[cfg(test)]
mod capability_tests;
mod construction;
mod dependency;
mod gradient_inputs;
mod stored_block;
mod stored_jacobian;
pub use gradient_inputs::{YGradientColumn, y_gradient_inputs};
pub use stored_block::StoredValue;
pub use stored_jacobian::{StoredEntry, StoredSource, stored_y_gradients};
mod isolated_value;
#[cfg(test)]
mod isolated_value_tests;
#[cfg(test)]
mod isolation_chain_tests;
mod isolation_program;
#[cfg(test)]
mod isolation_program_tests;
#[cfg(test)]
mod prepared_compute_block_tests;
#[cfg(test)]
mod replaced_programs_tests;
mod support;
mod target_value_plan;
mod tensor_affine_assignment;
#[cfg(test)]
mod tensor_affine_assignment_tests;
mod torn_sweep;
#[cfg(test)]
mod torn_sweep_failable_tests;
#[cfg(test)]
mod torn_sweep_run_tests;
#[cfg(test)]
mod zero_assignment_tests;

use std::cell::{OnceCell, RefCell};

use crate::compute_block_scalarize::scalarize_product as checked_product;
use crate::tensor_policy::{
    LinearSolveKernel, MatMulKernel, select_linear_solve_kernel, select_matmul_kernel,
};
use crate::{
    EvalSolveError, OutputCursor, PreparedLazyRowPlan, PreparedRowEval, RowEvalContext,
    RowEvalScratch, RowInputRequirements, SimulationRuntimeState, SpecializedRowProgram,
    compute_block_scalarize::{
        checked_contiguous_output_count, scalar_program_output_count,
        scalar_program_output_indices, tensor_output_count, validate_affine_stride_metadata,
    },
    eval_prevalidated_discard_output_program, eval_prevalidated_single_output_program,
    eval_program_no_output, eval_row_prepared_maybe_fast,
    linear_solve::solve_all_unchecked,
    record_solve_block_eval, required_registers, row_input_requirements,
    validate_input_requirements, validate_input_requirements_with_span, validate_output_len,
};
use affine_eval::*;
#[cfg(test)]
use assignment_shape::checked_expr_eval_len;
use assignment_shape::eval_assignment_shape;
use assignment_shape::target_assignment_shapes_with_output_offsets;
pub use assignment_shape::{target_assignment_shape, target_assignment_shapes};
pub use construction::{PreparedEvaluationBlock, replaced_programs};
use dependency::parameter_static_y_gradient;
pub(crate) use dependency::{row_reads_y_index, row_y_input_ranges};
pub use isolation_program::{TargetIsolationProgram, TornSweepRun};
use rumoca_core::StructuredIndexDomain;
use rumoca_ir_solve::AlgebraicRefreshRow;
#[cfg(test)]
use rumoca_ir_solve::BinaryOp;
use rumoca_ir_solve::program_parameter_indices as row_parameter_indices;
use rumoca_ir_solve::{
    AffineStencilConstStride, AffineStencilLoadStride, ComputeBlock, ComputeNode, LinearOp,
    ScalarProgramBlock, StructuralPattern, TargetAssignmentShape, TensorOutputMap,
};
pub(crate) use support::non_causal_linear_op;
use support::*;
pub use target_value_plan::PreparedTargetValuePlan;
pub use torn_sweep::{PreparedTornSweep, TornSweepComposite, TornSweepStatus};

/// Reusable evaluator for one Solve-IR row block.
pub struct PreparedScalarProgramBlock {
    block: ScalarProgramBlock,
    output_count: usize,
    row_outputs: Box<PreparedRowOutputMetadata>,
    row_registers: Vec<usize>,
    row_lazy_plans: Vec<Option<PreparedLazyRowPlan>>,
    row_requirements: Vec<RowInputRequirements>,
    row_reverse_y_gradient_supported: Vec<bool>,
    row_is_causal: Vec<bool>,
    row_execution: Vec<OnceCell<rumoca_ir_solve::ScalarProgramExecutionYDependency>>,
    /// Programs holding an assertion observation, which only the checked
    /// event-action adapter evaluates, so no execution backend compiles them.
    row_requires_checked_observation: Vec<bool>,
    /// Each program's assignment shapes, derived on the first query: a large
    /// model prepares many programs whose shapes no reader ever asks for.
    row_assignment_shapes: Vec<OnceCell<AssignmentShapes>>,
    target_value_families: RefCell<target_value_plan::TargetValueFamilies>,
    row_tensor_affine_assignments: Vec<tensor_affine_assignment::PreparedTensorAffineAssignments>,
    row_parameter_indices: Vec<Box<[usize]>>,
    row_parameter_static_y_gradient_params: Vec<Option<Box<[usize]>>>,
    /// The facts every program was prepared with; a replaced program is
    /// prepared with the same ones.
    facts: construction::RowFacts,
    requirements: RowInputRequirements,
    scratch: RefCell<RowEvalScratch>,
    row_output_scratch: RefCell<Vec<f64>>,
}

/// A prepared isolation shape and the exact execution-read certificate of its
/// target coordinate. Both are derived from the same immutable row program.
#[derive(Clone)]
struct PreparedAssignmentShape {
    output: usize,
    shape: TargetAssignmentShape,
    exact: bool,
}
type AssignmentShapes = Box<[PreparedAssignmentShape]>;

/// One unchecked, output-specific request for a compiler-certified target assignment.
pub struct TargetAssignmentOutputRequest<'a> {
    pub row_idx: usize,
    pub output_offset: usize,
    pub target_y_index: usize,
    pub y: &'a [f64],
    pub p: &'a [f64],
    pub t: f64,
    pub context: RowEvalContext<'a>,
}

impl PreparedScalarProgramBlock {
    pub fn block(&self) -> &ScalarProgramBlock {
        &self.block
    }

    /// Number of outputs this block produces (one per `StoreOutput`), which a
    /// matmul/linsolve program may exceed its program count for. Consumers size
    /// their output buffers from this.
    pub fn len(&self) -> usize {
        self.output_count
    }

    pub fn is_empty(&self) -> bool {
        self.block.is_empty()
    }

    pub fn requirements(&self) -> RowInputRequirements {
        self.requirements
    }

    pub fn reverse_row_y_gradient_supported(&self, row_idx: usize) -> bool {
        self.row_reverse_y_gradient_supported
            .get(row_idx)
            .copied()
            .unwrap_or(false)
    }

    /// Whether the row's complete solver-Y gradient depends only on parameters.
    pub fn certifies_parameter_static_y_gradient(&self, row_idx: usize) -> bool {
        self.row_parameter_static_y_gradient_params
            .get(row_idx)
            .is_some_and(Option::is_some)
    }

    /// Exact parameter slots whose bit patterns key a certified row gradient.
    pub fn parameter_static_y_gradient_params(&self, row_idx: usize) -> Option<&[usize]> {
        self.row_parameter_static_y_gradient_params
            .get(row_idx)?
            .as_deref()
    }

    /// What each nonzero column of the row's solver-Y gradient reads besides
    /// the row's parameters, or `None` when the row is not plain scalar
    /// arithmetic. A block certifies a row from the columns of its own
    /// unknowns alone. Derived from the program at each call: only an affine
    /// projection block asks, once, for its own rows.
    pub fn y_gradient_inputs(&self, row_idx: usize) -> Option<Vec<YGradientColumn>> {
        y_gradient_inputs(self.block.program(row_idx)?)
    }

    /// Exact parameter slots read by one retained scalar/tensor program.
    pub fn row_parameter_indices(&self, row_idx: usize) -> Option<&[usize]> {
        self.row_parameter_indices.get(row_idx).map(Box::as_ref)
    }

    pub fn reverse_row_unsupported_op_kinds(
        &self,
        row_idx: usize,
    ) -> impl Iterator<Item = &'static str> + '_ {
        self.block
            .programs()
            .get(row_idx)
            .into_iter()
            .flatten()
            .filter(|op| !crate::reverse::reverse_row_op_supported(op))
            .map(LinearOp::kind_name)
    }

    /// Reverse-mode VJP: accumulate `Jᵀ · output_cotangents` of this block into
    /// `cot` at the `LoadY` / `LoadP` / `LoadSeed` input sites (Track A scalar
    /// reverse core). The caller can reuse `scratch` across evaluations.
    /// Executed loop iterations retain their intermediates until the reverse sweep.
    pub fn reverse_vjp(
        &self,
        inputs: &crate::reverse::ReverseInputs<'_>,
        output_cotangents: &[f64],
        cot: &mut crate::reverse::ReverseCotangents<'_>,
        scratch: &mut crate::reverse::ReverseScratch,
    ) -> Result<(), EvalSolveError> {
        crate::reverse::reverse_scalar_block_vjp(
            &crate::reverse::ScalarVjpProgram {
                block: &self.block,
                row_registers: &self.row_registers,
                requirements: self.requirements,
            },
            inputs,
            output_cotangents,
            cot,
            scratch,
        )
    }

    /// Evaluate the complete solver-`y` gradient of one scalar residual row.
    /// An absent or non-scalar row returns `false`. Missing rules return errors.
    /// Automatic solver selection can query `reverse_row_y_gradient_supported` first.
    pub fn reverse_row_y_gradient(
        &self,
        row_idx: usize,
        inputs: &crate::reverse::ReverseInputs<'_>,
        gradient: &mut [f64],
        scratch: &mut crate::reverse::ReverseScratch,
    ) -> Result<bool, EvalSolveError> {
        let Some(requirements) = self.row_requirements.get(row_idx).copied() else {
            return Ok(false);
        };
        validate_output_len(gradient, inputs.y.len())?;
        validate_input_requirements(requirements, inputs.y, inputs.p, inputs.context.seed)?;
        record_solve_block_eval("scalar_reverse_row", self.output_count, 1);
        crate::reverse::reverse_scalar_row_y_gradient(
            &crate::reverse::ScalarVjpProgram {
                block: &self.block,
                row_registers: &self.row_registers,
                requirements,
            },
            row_idx,
            inputs,
            gradient,
            scratch,
        )
    }

    pub fn eval_with_context(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
        out: &mut [f64],
    ) -> Result<(), EvalSolveError> {
        let local_runtime_state;
        let context = match context.runtime_state {
            Some(_) => context,
            None => {
                local_runtime_state = SimulationRuntimeState::new();
                context.with_runtime_state(&local_runtime_state)
            }
        };
        validate_output_len(out, self.output_count)?;
        validate_input_requirements(self.requirements, y, p, context.seed)?;
        out.fill(0.0);
        let mut scratch = self.scratch.borrow_mut();
        self.eval_rows_unchecked(y, p, t, context, out, &mut scratch)
    }

    pub fn eval_row_with_context(
        &self,
        row_idx: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<f64, EvalSolveError> {
        self.eval_row_inner(RowEvalRequest {
            row_idx,
            y,
            p,
            t,
            context,
            validate_inputs: true,
            label: "scalar_row",
        })
    }

    pub fn eval_row_unchecked_with_context(
        &self,
        row_idx: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<f64, EvalSolveError> {
        self.eval_row_inner(RowEvalRequest {
            row_idx,
            y,
            p,
            t,
            context,
            validate_inputs: false,
            label: "scalar_row_unchecked",
        })
    }

    pub fn eval_row_output_unchecked_with_context(
        &self,
        row_idx: usize,
        output_offset: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<f64, EvalSolveError> {
        self.eval_row_output_inner(RowOutputRequest {
            row_idx,
            output_offset,
            y,
            p,
            t,
            context,
            validate_inputs: false,
            label: "scalar_row_output_unchecked",
        })
    }

    fn eval_row_inner(&self, request: RowEvalRequest<'_>) -> Result<f64, EvalSolveError> {
        let span = self.block.program_span(request.row_idx);
        let row =
            self.block
                .programs()
                .get(request.row_idx)
                .ok_or(EvalSolveError::OutputTooSmall {
                    required: checked_required_row_count(request.row_idx)?,
                    len: self.block.row_count(),
                    span,
                })?;
        self.require_row_output_count(request.row_idx, 1, span)?;
        if request.validate_inputs {
            validate_input_requirements_with_span(
                self.row_requirements[request.row_idx],
                request.y,
                request.p,
                request.context.seed,
                span,
            )?;
        }
        let mut scratch = self.scratch.borrow_mut();
        record_solve_block_eval(request.label, self.output_count, 1);
        eval_prevalidated_single_output_program(
            PreparedRowEval::new(
                row,
                self.row_registers[request.row_idx],
                request.y,
                request.p,
                request.t,
                request.context,
            )
            .with_lazy_plan(self.row_lazy_plans[request.row_idx].as_ref())
            .with_source_span(span),
            true,
            &mut scratch,
        )
        .map_err(|error| error.with_source_span(span))
    }

    fn eval_row_output_inner(&self, request: RowOutputRequest<'_>) -> Result<f64, EvalSolveError> {
        let mut out = self.row_output_scratch.borrow_mut();
        let mut scratch = self.scratch.borrow_mut();
        self.eval_row_output_with_scratch(request, &mut scratch, &mut out)
    }

    /// Core of [`Self::eval_row_output_inner`] with caller-owned scratch, so a
    /// batched sweep borrows each scratch cell once instead of once per row.
    /// Both entry points share this body; they cannot diverge.
    fn eval_row_output_with_scratch(
        &self,
        request: RowOutputRequest<'_>,
        scratch: &mut RowEvalScratch,
        out: &mut Vec<f64>,
    ) -> Result<f64, EvalSolveError> {
        let row =
            self.block
                .programs()
                .get(request.row_idx)
                .ok_or(EvalSolveError::OutputTooSmall {
                    required: checked_required_row_count(request.row_idx)?,
                    len: self.block.row_count(),
                    span: self.block.program_span(request.row_idx),
                })?;
        if request.validate_inputs {
            validate_input_requirements_with_span(
                self.row_requirements[request.row_idx],
                request.y,
                request.p,
                request.context.seed,
                self.block.program_span(request.row_idx),
            )?;
        }
        let output_count = self.row_output_count(request.row_idx).ok_or_else(|| {
            invalid_prepared_row("prepared row output metadata is missing the requested row")
        })?;
        if request.output_offset >= output_count {
            return Err(EvalSolveError::OutputTooSmall {
                required: request.output_offset.checked_add(1).ok_or_else(|| {
                    invalid_prepared_row("row output offset overflows output count")
                })?,
                len: output_count,
                span: self.block.program_span(request.row_idx),
            });
        }
        reserve_prepared_vec_capacity(
            out,
            output_count,
            "prepared row output scratch count",
            self.block.program_span(request.row_idx),
        )?;
        out.resize(output_count, 0.0);
        out[..output_count].fill(0.0);
        record_solve_block_eval(request.label, self.output_count, output_count);
        let mut sink = OutputCursor::new(out);
        eval_row_prepared_maybe_fast(
            PreparedRowEval::new(
                row,
                self.row_registers[request.row_idx],
                request.y,
                request.p,
                request.t,
                request.context,
            )
            .with_lazy_plan(self.row_lazy_plans[request.row_idx].as_ref())
            .with_source_span(self.block.program_span(request.row_idx)),
            true,
            scratch,
            &mut sink,
        )
        .map_err(|error| error.with_source_span(self.block.program_span(request.row_idx)))?;
        Ok(out[request.output_offset])
    }

    pub fn eval_target_assignment_row_with_context(
        &self,
        row_idx: usize,
        target_y_index: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<Option<f64>, EvalSolveError> {
        self.eval_target_assignment_row_inner(TargetAssignmentRowRequest {
            row_idx,
            output_offset: None,
            target_y_index,
            y,
            p,
            t,
            context,
            validate_inputs: true,
            label: "target_row",
        })
    }

    /// True when the row's program loads the given solver-Y slot.
    pub fn row_reads_y(&self, row_idx: usize, y_index: usize) -> bool {
        self.block
            .programs()
            .get(row_idx)
            .is_some_and(|row| row_reads_y_index(row, y_index))
    }

    /// True when the row was lowered with an explicit assignment shape
    /// (`target = expr`); its full program then evaluates the residual, while
    /// shapeless rows with an implicit target evaluate the target value.
    pub fn row_has_assignment_shape(&self, row_idx: usize) -> bool {
        self.assignment_shapes(row_idx)
            .is_some_and(|shapes| !shapes.is_empty())
    }

    /// The assignment shapes of program `row_idx`, with their output offsets,
    /// derived on first use. A block prepared with evaluation facts has none.
    fn assignment_shapes(&self, row_idx: usize) -> Option<&[PreparedAssignmentShape]> {
        let program = self.block.program(row_idx)?;
        let shapes = self.row_assignment_shapes.get(row_idx)?;
        Some(shapes.get_or_init(|| self.prepare_assignment_shapes(row_idx, program)))
    }

    fn prepare_assignment_shapes(&self, row_idx: usize, program: &[LinearOp]) -> AssignmentShapes {
        if matches!(self.facts, construction::RowFacts::Evaluation) {
            return AssignmentShapes::default();
        }
        target_assignment_shapes_with_output_offsets(program)
            .into_iter()
            .map(|(output, shape)| {
                let exact = self.is_causal_row(row_idx)
                    && self.execution_independent_of_target(
                        row_idx,
                        &shape,
                        shape.target_y_index(),
                    );
                PreparedAssignmentShape {
                    output,
                    shape,
                    exact,
                }
            })
            .collect()
    }

    pub fn row_output_count(&self, row_idx: usize) -> Option<usize> {
        let start = *self.row_outputs.offsets.get(row_idx)?;
        let end = *self.row_outputs.offsets.get(row_idx.checked_add(1)?)?;
        end.checked_sub(start)
    }

    pub fn row_output_index(&self, row_idx: usize, output_offset: usize) -> Option<usize> {
        if output_offset >= self.row_output_count(row_idx)? {
            return None;
        }
        let stored_ordinal = self.row_outputs.offsets[row_idx].checked_add(output_offset)?;
        self.block.output_indices().get(stored_ordinal).copied()
    }

    /// Resolve a logical block output to its sole scalar program row.
    /// Assignment-shape evaluation is row-based, while tensor/scalarized
    /// compute blocks may place rows through a non-identity output map.
    pub fn single_output_row_for_output_index(&self, output_index: usize) -> Option<usize> {
        self.row_outputs
            .single_rows
            .get(output_index)
            .cloned()
            .flatten()
    }

    /// Resolve one logical block output to its producing program and the
    /// output's offset inside that program.
    pub fn row_output_position(&self, output_index: usize) -> Option<(usize, usize)> {
        self.row_outputs
            .positions
            .get(output_index)
            .cloned()
            .flatten()
    }

    pub fn can_evaluate_target_assignment_output(
        &self,
        row_idx: usize,
        output_offset: usize,
        target_y_index: usize,
    ) -> bool {
        let Some(row) = self.block.programs().get(row_idx) else {
            return false;
        };
        self.assignment_shape_for_output(row_idx, output_offset, target_y_index)
            .is_some()
            || !row_output_depends_on_y_index(row, output_offset, target_y_index)
    }

    pub(crate) fn can_evaluate_declared_target_assignment(
        &self,
        row_idx: usize,
        output_offset: usize,
        target_y_index: usize,
    ) -> bool {
        self.can_evaluate_target_assignment_output(row_idx, output_offset, target_y_index)
    }

    pub(crate) fn certifies_direct_target_assignment(
        &self,
        row_idx: usize,
        output_offset: usize,
        target_y_index: usize,
    ) -> bool {
        self.prepared_assignment_for_output(row_idx, output_offset, target_y_index)
            .is_some_and(|assignment| assignment.exact && assignment.shape.is_direct())
    }

    pub fn certifies_exact_target_assignment_output(
        &self,
        row_idx: usize,
        output_offset: usize,
        target_y_index: usize,
    ) -> bool {
        self.prepared_assignment_for_output(row_idx, output_offset, target_y_index)
            .is_some_and(|assignment| assignment.exact)
    }

    /// Whether program `row_idx` holds an assertion observation, a fact fixed
    /// when the block is prepared: its execution needs an issued source/action
    /// observation adapter that retains exact invocation captures.
    #[must_use]
    pub fn program_requires_checked_observation(&self, row_idx: usize) -> bool {
        self.row_requires_checked_observation
            .get(row_idx)
            .copied()
            .unwrap_or(false)
    }

    fn execution_independent_of_target(
        &self,
        row: usize,
        shape: &TargetAssignmentShape,
        target: usize,
    ) -> bool {
        let (Some(program), Some(proof)) =
            (self.block.programs().get(row), self.row_execution.get(row))
        else {
            return false;
        };
        proof
            .get_or_init(|| rumoca_ir_solve::ScalarProgramExecutionYDependency::new(program))
            .prefix(shape.expr_eval_len())
            .is_some_and(|reads| !reads.contains(target))
    }

    fn is_causal_row(&self, row_idx: usize) -> bool {
        self.row_is_causal.get(row_idx).copied().unwrap_or(false)
    }

    pub fn exact_target_assignment_output_program(
        &self,
        row_idx: usize,
        output_offset: usize,
        target_y_index: usize,
    ) -> Option<Vec<LinearOp>> {
        let row = self.block.programs().get(row_idx)?;
        if !self.is_causal_row(row_idx) {
            return None;
        }
        let assignment =
            self.prepared_assignment_for_output(row_idx, output_offset, target_y_index)?;
        if !assignment.exact {
            return None;
        }
        let shape = &assignment.shape;
        let mut program = row
            .get(..shape.expr_eval_len())?
            .iter()
            .filter(|op| {
                !matches!(
                    op,
                    LinearOp::StoreOutput { .. } | LinearOp::StoreOutputRange { .. }
                )
            })
            .cloned()
            .collect::<Vec<_>>();
        let result = AssignmentProgramBuilder::new(&mut program)?.materialize(shape)?;
        program.push(LinearOp::StoreOutput { src: result });
        Some(program)
    }

    /// Materialize independent outputs of one shared source program together.
    ///
    /// This is valid only when no isolated value reads another target in the
    /// group. The backend then evaluates the common prefix once and commits all
    /// outputs together, preserving the array-equation's simultaneous value
    /// semantics without reconstructing expanded scalar programs.
    pub fn exact_target_assignment_group_program(
        &self,
        row_idx: usize,
        output_targets: &[(usize, usize)],
    ) -> Option<Vec<LinearOp>> {
        if let [(output_offset, target)] = output_targets {
            return self.exact_target_assignment_output_program(row_idx, *output_offset, *target);
        }
        let row = self.block.programs().get(row_idx)?;
        if !self.is_causal_row(row_idx) {
            return None;
        }
        let shapes = output_targets
            .iter()
            .copied()
            .map(|(output, target)| self.assignment_shape_for_output(row_idx, output, target))
            .collect::<Option<Vec<_>>>()?;
        for (&(_, owner), shape) in output_targets.iter().zip(&shapes) {
            if output_targets.iter().copied().any(|(_, candidate)| {
                candidate != owner && assignment_shape_reads_y_index(row, shape, candidate)
            }) {
                return None;
            }
        }
        let prefix_len = shapes.iter().map(|shape| shape.expr_eval_len()).max()?;
        let mut program = row
            .get(..prefix_len)?
            .iter()
            .filter(|op| {
                !matches!(
                    op,
                    LinearOp::StoreOutput { .. } | LinearOp::StoreOutputRange { .. }
                )
            })
            .cloned()
            .collect::<Vec<_>>();
        let mut builder = AssignmentProgramBuilder::new(&mut program)?;
        for shape in shapes {
            let result = builder.materialize(shape)?;
            builder.program.push(LinearOp::StoreOutput { src: result });
        }
        Some(program)
    }

    /// Return the active branch specialization learned by the reference
    /// evaluator for `row_idx`, if that row has already been evaluated.
    /// Execution adapters must validate the appended guards on every call and
    /// fall back to this prepared evaluator when any guard changes.
    pub fn specialized_row_program(&self, row_idx: usize) -> Option<SpecializedRowProgram> {
        let row = self.block.programs().get(row_idx)?;
        self.row_lazy_plans
            .get(row_idx)?
            .as_ref()?
            .specialization(row)
    }

    /// Whether this row retains a dependency-driven execution plan capable of
    /// learning one active conditional specialization without evaluating the
    /// inactive tensor branches first.
    pub fn has_lazy_row_plan(&self, row_idx: usize) -> bool {
        self.row_lazy_plans
            .get(row_idx)
            .is_some_and(Option::is_some)
    }

    pub fn eval_target_assignment_row_unchecked_with_context(
        &self,
        row_idx: usize,
        target_y_index: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<Option<f64>, EvalSolveError> {
        self.eval_target_assignment_row_inner(TargetAssignmentRowRequest {
            row_idx,
            output_offset: None,
            target_y_index,
            y,
            p,
            t,
            context,
            validate_inputs: false,
            label: "target_row_unchecked",
        })
    }

    pub fn eval_target_assignment_output_unchecked_with_context(
        &self,
        request: TargetAssignmentOutputRequest<'_>,
    ) -> Result<Option<f64>, EvalSolveError> {
        self.eval_target_assignment_row_inner(TargetAssignmentRowRequest {
            row_idx: request.row_idx,
            output_offset: Some(request.output_offset),
            target_y_index: request.target_y_index,
            y: request.y,
            p: request.p,
            t: request.t,
            context: request.context,
            validate_inputs: false,
            label: "target_output_unchecked",
        })
    }

    pub fn eval_row_outputs_unchecked_with_context(
        &self,
        row_idx: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
        out: &mut Vec<f64>,
    ) -> Result<(), EvalSolveError> {
        let row = self
            .block
            .programs()
            .get(row_idx)
            .ok_or(EvalSolveError::OutputTooSmall {
                required: checked_required_row_count(row_idx)?,
                len: self.block.row_count(),
                span: self.block.program_span(row_idx),
            })?;
        let output_count = self.row_output_count(row_idx).ok_or_else(|| {
            invalid_prepared_row("prepared row output metadata is missing the requested row")
        })?;
        out.resize(output_count, 0.0);
        out.fill(0.0);
        let mut scratch = self.scratch.borrow_mut();
        record_solve_block_eval(
            "scalar_row_outputs_unchecked",
            self.output_count,
            output_count,
        );
        let mut sink = OutputCursor::new(out.as_mut_slice());
        eval_row_prepared_maybe_fast(
            PreparedRowEval::new(row, self.row_registers[row_idx], y, p, t, context)
                .with_lazy_plan(self.row_lazy_plans[row_idx].as_ref())
                .with_source_span(self.block.program_span(row_idx)),
            true,
            &mut scratch,
            &mut sink,
        )
        .map_err(|error| error.with_source_span(self.block.program_span(row_idx)))
    }

    pub fn apply_target_assignment_rows_unchecked_with_context<'a, I>(
        &self,
        rows: I,
        mut program_row: impl FnMut(&AlgebraicRefreshRow) -> Option<usize>,
        y: &mut [f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<(), EvalSolveError>
    where
        I: IntoIterator<Item = &'a AlgebraicRefreshRow>,
        I::IntoIter: ExactSizeIterator,
    {
        let local_runtime_state;
        let context = match context.runtime_state {
            Some(_) => context,
            None => {
                local_runtime_state = SimulationRuntimeState::new();
                context.with_runtime_state(&local_runtime_state)
            }
        };
        let rows = rows.into_iter();
        let mut scratch = self.scratch.borrow_mut();
        record_solve_block_eval("target_rows_batch", self.output_count, rows.len());
        for row in rows {
            let row_idx = program_row(row).ok_or_else(|| {
                invalid_prepared_row("target assignment source projection is incomplete")
            })?;
            let shape = row.assignment_shape().ok_or_else(|| {
                invalid_prepared_row_with_span(
                    "batched target assignment row has no selected assignment shape",
                    self.block.program_span(row_idx),
                )
            })?;
            if shape.target_y_index() != row.target_index() {
                return Err(invalid_prepared_row_with_span(
                    "batched target assignment shape does not match its refresh target",
                    self.block.program_span(row_idx),
                ));
            }
            let value =
                self.eval_target_assignment_row_with_scratch(TargetAssignmentScratchRequest {
                    row_idx,
                    shape,
                    y,
                    p,
                    t,
                    context,
                    scratch: &mut scratch,
                })?;
            y[row.target_index()] = value;
        }
        Ok(())
    }

    fn eval_target_assignment_row_inner(
        &self,
        request: TargetAssignmentRowRequest<'_>,
    ) -> Result<Option<f64>, EvalSolveError> {
        let span = self.block.program_span(request.row_idx);
        let row =
            self.block
                .programs()
                .get(request.row_idx)
                .ok_or(EvalSolveError::OutputTooSmall {
                    required: checked_required_row_count(request.row_idx)?,
                    len: self.block.row_count(),
                    span,
                })?;
        if request.validate_inputs {
            validate_input_requirements_with_span(
                self.row_requirements[request.row_idx],
                request.y,
                request.p,
                request.context.seed,
                span,
            )?;
        }
        record_solve_block_eval(request.label, self.output_count, 1);
        let selected_output = request.output_offset.unwrap_or(0);
        let Some(shape) = self.assignment_shape_for_output(
            request.row_idx,
            selected_output,
            request.target_y_index,
        ) else {
            // No assignment shape means the row is an ordinary residual. It is
            // only reusable for a target update when it does not read that same
            // target slot; otherwise the parent receives None and tries another row.
            if self
                .assignment_shapes(request.row_idx)
                .is_some_and(|shapes| {
                    shapes
                        .iter()
                        .any(|assignment| assignment.output == selected_output)
                })
            {
                return Ok(None);
            }
            if let Some(output_offset) = request.output_offset {
                let output = self.eval_row_output_inner(RowOutputRequest {
                    row_idx: request.row_idx,
                    output_offset,
                    y: request.y,
                    p: request.p,
                    t: request.t,
                    context: request.context,
                    validate_inputs: false,
                    label: request.label,
                })?;
                return Ok((!row_output_depends_on_y_index(
                    row,
                    output_offset,
                    request.target_y_index,
                ))
                .then_some(output));
            }
            self.require_row_output_count(request.row_idx, 1, span)?;
            let mut scratch = self.scratch.borrow_mut();
            let output = eval_prevalidated_single_output_program(
                PreparedRowEval::new(
                    row,
                    self.row_registers[request.row_idx],
                    request.y,
                    request.p,
                    request.t,
                    request.context,
                )
                .with_lazy_plan(self.row_lazy_plans[request.row_idx].as_ref())
                .with_source_span(span),
                true,
                &mut scratch,
            )
            .map_err(|error| error.with_source_span(span))?;
            return Ok(
                (!row_output_depends_on_y_index(row, 0, request.target_y_index)).then_some(output),
            );
        };
        let mut scratch = self.scratch.borrow_mut();
        self.eval_target_assignment_row_with_scratch(TargetAssignmentScratchRequest {
            row_idx: request.row_idx,
            shape,
            y: request.y,
            p: request.p,
            t: request.t,
            context: request.context,
            scratch: &mut scratch,
        })
        .map(Some)
    }

    fn require_row_output_count(
        &self,
        row_idx: usize,
        expected: usize,
        span: Option<rumoca_core::Span>,
    ) -> Result<(), EvalSolveError> {
        let actual = self.row_output_count(row_idx).ok_or_else(|| {
            invalid_prepared_row_with_span("prepared row output metadata is missing", span)
        })?;
        if actual == expected {
            return Ok(());
        }
        Err(EvalSolveError::InvalidRow {
            message: format!(
                "single-program evaluation expected {expected} outputs, found {actual}"
            ),
            span,
        })
    }

    fn eval_target_assignment_row_with_scratch(
        &self,
        request: TargetAssignmentScratchRequest<'_>,
    ) -> Result<f64, EvalSolveError> {
        let row =
            self.block
                .programs()
                .get(request.row_idx)
                .ok_or(EvalSolveError::OutputTooSmall {
                    required: checked_required_row_count(request.row_idx)?,
                    len: self.block.row_count(),
                    span: self.block.program_span(request.row_idx),
                })?;
        let shape = request.shape;
        if matches!(shape, TargetAssignmentShape::TensorAffine { .. }) {
            let span = self.block.program_span(request.row_idx);
            let assignment =
                self.row_tensor_affine_assignments[request.row_idx].selected(row, shape, span)?;
            return assignment.eval(request, span);
        }
        eval_prevalidated_discard_output_program(
            PreparedRowEval::new(
                &row[..shape.expr_eval_len()],
                self.row_registers[request.row_idx],
                request.y,
                request.p,
                request.t,
                request.context,
            )
            .with_source_span(self.block.program_span(request.row_idx)),
            true,
            &mut *request.scratch,
        )
        .map_err(|error| error.with_source_span(self.block.program_span(request.row_idx)))?;
        eval_assignment_shape(
            shape,
            request.row_idx,
            &request.scratch.regs,
            self.block.program_span(request.row_idx),
        )
        .map_err(|error| error.with_source_span(self.block.program_span(request.row_idx)))
    }

    pub(crate) fn assignment_shape_for_output(
        &self,
        row_idx: usize,
        output_offset: usize,
        target_y_index: usize,
    ) -> Option<&TargetAssignmentShape> {
        self.prepared_assignment_for_output(row_idx, output_offset, target_y_index)
            .map(|assignment| &assignment.shape)
    }

    fn prepared_assignment_for_output(
        &self,
        row_idx: usize,
        output_offset: usize,
        target_y_index: usize,
    ) -> Option<&PreparedAssignmentShape> {
        self.assignment_shapes(row_idx)?.iter().find(|assignment| {
            assignment.output == output_offset
                && assignment.shape.target_y_index() == target_y_index
        })
    }

    fn eval_rows_unchecked(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
        out: &mut [f64],
        scratch: &mut RowEvalScratch,
    ) -> Result<(), EvalSolveError> {
        record_solve_block_eval(
            "scalar_rows_unchecked",
            self.output_count,
            self.output_count,
        );
        let mut sink = OutputCursor::with_output_indices(out, self.block.output_indices());
        for (row_idx, row) in self.block.programs().iter().enumerate() {
            eval_row_prepared_maybe_fast(
                PreparedRowEval::new(row, self.row_registers[row_idx], y, p, t, context)
                    .with_lazy_plan(self.row_lazy_plans[row_idx].as_ref())
                    .with_source_span(self.block.program_span(row_idx)),
                true,
                scratch,
                &mut sink,
            )
            .map_err(|error| error.with_source_span(self.block.program_span(row_idx)))?;
        }
        Ok(())
    }
}

struct RowEvalRequest<'a> {
    row_idx: usize,
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    context: RowEvalContext<'a>,
    validate_inputs: bool,
    label: &'static str,
}

struct RowOutputRequest<'a> {
    row_idx: usize,
    output_offset: usize,
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    context: RowEvalContext<'a>,
    validate_inputs: bool,
    label: &'static str,
}

struct TargetAssignmentRowRequest<'a> {
    row_idx: usize,
    output_offset: Option<usize>,
    target_y_index: usize,
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    context: RowEvalContext<'a>,
    validate_inputs: bool,
    label: &'static str,
}

struct TargetAssignmentScratchRequest<'a> {
    row_idx: usize,
    shape: &'a TargetAssignmentShape,
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    context: RowEvalContext<'a>,
    scratch: &'a mut RowEvalScratch,
}

struct AssignmentProgramBuilder<'a> {
    program: &'a mut Vec<LinearOp>,
}

/// Whether a constant assignment-shape coefficient can never trip the
/// per-row singular-coefficient check.
fn constant_coefficient_is_regular(coefficient: f64) -> bool {
    coefficient != 0.0 && coefficient.is_finite()
}

pub(crate) fn assignment_shape_reads_y_index(
    row: &[LinearOp],
    shape: &TargetAssignmentShape,
    y_index: usize,
) -> bool {
    assignment_shape_reads_any_y_index(row, shape, &[y_index])
}

/// Whether the isolated value of `shape` depends on any of `y_indices`
/// within its expression prefix, from one dependency analysis of that prefix.
pub(crate) fn assignment_shape_reads_any_y_index(
    row: &[LinearOp],
    shape: &TargetAssignmentShape,
    y_indices: &[usize],
) -> bool {
    let Some(expression_prefix) = row.get(..shape.expr_eval_len()) else {
        return true;
    };
    let dependency = rumoca_ir_solve::ScalarProgramYDependency::new(expression_prefix);
    shape.value_registers().any(|register| {
        y_indices
            .iter()
            .any(|&y_index| dependency.depends_on(register, y_index))
    })
}

impl<'a> AssignmentProgramBuilder<'a> {
    fn new(program: &'a mut Vec<LinearOp>) -> Option<Self> {
        required_registers(program).ok()?;
        Some(Self { program })
    }

    fn materialize(&mut self, shape: &TargetAssignmentShape) -> Option<u32> {
        rumoca_ir_solve::materialize_target_assignment(shape, self.program)
            .map(|(result, _)| result)
    }

    /// Materialize a shape for the torn sweep's compiled assignment schedule,
    /// which cannot raise the per-row path's singular-coefficient error. For
    /// an evaluated (register) coefficient the isolated value is poisoned to
    /// NaN whenever the coefficient is non-finite, so the schedule's consumer
    /// declines exactly where the per-row path raises; a zero coefficient
    /// already yields a non-finite quotient. Shapes with a constant singular
    /// coefficient return `None`: the per-row path declines them on every
    /// call, and the caller keeps the interpreted path that reproduces that.
    fn materialize_poisoning_singular(&mut self, shape: &TargetAssignmentShape) -> Option<u32> {
        match shape {
            TargetAssignmentShape::Affine {
                coefficient_reg: None,
                coefficient_scale,
                ..
            }
            | TargetAssignmentShape::Additive {
                coefficient: coefficient_scale,
                ..
            } if !constant_coefficient_is_regular(*coefficient_scale) => None,
            _ => self.materialize(shape),
        }
    }
}

pub(crate) fn row_output_depends_on_y_index(
    row: &[LinearOp],
    output_offset: usize,
    target_y_index: usize,
) -> bool {
    row.iter()
        .filter_map(|op| match *op {
            LinearOp::StoreOutput { src } => Some(src),
            _ => None,
        })
        .nth(output_offset)
        .is_none_or(|source| dependency::reg_depends_on_y_index(row, source, target_y_index))
}

/// Reusable evaluator for a full tensor-aware Solve-IR compute block.
///
/// This is an execution preparation, not another lowering phase: it preserves
/// the original `ComputeNode` structure and only precomputes validation data.
pub struct PreparedComputeBlock {
    label: &'static str,
    nodes: Vec<PreparedComputeNode>,
    len: usize,
    requirements: RowInputRequirements,
    scratch: RefCell<RowEvalScratch>,
}

/// Output-range refresh request for a prepared compute node.
///
/// `pub` for `rumoca_solver::runtime::solve_runtime`, which batches algebraic
/// refreshes through this entry point.
pub struct ComputeNodeOutputRangeRequest<'a> {
    pub start: usize,
    pub len: usize,
    pub y: &'a [f64],
    pub p: &'a [f64],
    pub t: f64,
    pub context: RowEvalContext<'a>,
    pub out: &'a mut Vec<f64>,
}

impl Clone for PreparedComputeBlock {
    fn clone(&self) -> Self {
        Self {
            label: self.label,
            nodes: self.nodes.clone(),
            len: self.len,
            requirements: self.requirements,
            scratch: RefCell::new(RowEvalScratch::default()),
        }
    }
}

impl PreparedComputeBlock {
    pub fn new(block: &ComputeBlock) -> Result<Self, EvalSolveError> {
        Self::new_with_label(block, "compute_block")
    }

    pub fn new_with_label(
        block: &ComputeBlock,
        label: &'static str,
    ) -> Result<Self, EvalSolveError> {
        let declared_len = block.len().map_err(EvalSolveError::from)?;
        let mut requirements = RowInputRequirements::default();
        let mut output_cursor = 0usize;
        let mut nodes = prepared_vec_with_capacity(
            block.nodes.len(),
            "prepared compute node count",
            first_compute_node_span(block),
        )?;
        for node in &block.nodes {
            let (prepared, next_output_cursor) =
                PreparedComputeNode::new_at_output_cursor(node, output_cursor)?;
            output_cursor = next_output_cursor;
            requirements = requirements.merge(prepared.requirements());
            nodes.push(prepared);
        }
        if output_cursor > declared_len {
            return Err(EvalSolveError::ShapeContract {
                message: format!(
                    "prepared {label} advanced to {output_cursor} outputs, beyond declared \
                     ComputeBlock length {declared_len}"
                ),
                span: first_compute_node_span(block),
            });
        }
        Ok(Self {
            label,
            nodes,
            len: declared_len,
            requirements,
            scratch: RefCell::new(RowEvalScratch::default()),
        })
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    pub fn requirements(&self) -> RowInputRequirements {
        self.requirements
    }

    pub fn eval_with_context(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
        out: &mut [f64],
    ) -> Result<(), EvalSolveError> {
        let local_runtime_state;
        let context = match context.runtime_state {
            Some(_) => context,
            None => {
                local_runtime_state = SimulationRuntimeState::new();
                context.with_runtime_state(&local_runtime_state)
            }
        };
        validate_output_len(out, self.len)?;
        validate_input_requirements(self.requirements, y, p, context.seed)?;
        out.fill(0.0);
        record_solve_block_eval(self.label, self.len, self.len);
        let mut scratch = self.scratch.borrow_mut();
        for node in &self.nodes {
            node.eval_into(ComputeNodeEvalRequest {
                y,
                p,
                t,
                context,
                out,
                scratch: &mut scratch,
                block_label: self.label,
                output_range: None,
            })?;
        }
        Ok(())
    }

    pub fn eval_node_covering_output_range_with_context(
        &self,
        request: ComputeNodeOutputRangeRequest<'_>,
    ) -> Result<bool, EvalSolveError> {
        let Some(end) = request.start.checked_add(request.len) else {
            return Err(EvalSolveError::ShapeContract {
                message: "prepared compute node output range overflows".to_string(),
                span: None,
            });
        };
        let Some(node) = self
            .nodes
            .iter()
            .find(|node| node.contiguous_output_range_covers(request.start, end))
        else {
            return Ok(false);
        };

        let local_runtime_state;
        let context = match request.context.runtime_state {
            Some(_) => request.context,
            None => {
                local_runtime_state = SimulationRuntimeState::new();
                request.context.with_runtime_state(&local_runtime_state)
            }
        };
        validate_input_requirements(self.requirements, request.y, request.p, context.seed)?;
        request.out.resize(self.len, 0.0);
        record_solve_block_eval(self.label, self.len, request.len);
        let mut scratch = self.scratch.borrow_mut();
        node.eval_into(ComputeNodeEvalRequest {
            y: request.y,
            p: request.p,
            t: request.t,
            context,
            out: request.out,
            scratch: &mut scratch,
            block_label: self.label,
            output_range: Some(request.start..end),
        })?;
        Ok(true)
    }
}

#[derive(Clone)]
enum PreparedComputeNode {
    ScalarPrograms(Box<PreparedScalarProgramBlock>),
    Affine {
        program: PreparedLinearOps,
        scalar_count: usize,
        extents: Vec<usize>,
        ordinal_strides: Vec<usize>,
        output_start: usize,
        output_strides: Vec<i128>,
        load_adjustments: Vec<PreparedAffineLoadAdjustment>,
        const_adjustments: Vec<PreparedAffineConstAdjustment>,
        contiguous_output_range: Option<(usize, usize)>,
        span: rumoca_core::Span,
        requirements: RowInputRequirements,
    },
    MatMul {
        setup: PreparedLinearOps,
        lhs_start: u32,
        rhs_start: u32,
        output_start: usize,
        lhs_len: usize,
        rhs_len: usize,
        output_len: usize,
        m: usize,
        k: usize,
        n: usize,
        kernel: MatMulKernel,
        lhs_pattern: StructuralPattern,
        rhs_pattern: StructuralPattern,
    },
    LinSolve {
        setup: PreparedLinearOps,
        matrix_start: u32,
        rhs_start: u32,
        output_start: usize,
        matrix_len: usize,
        n: usize,
        kernel: LinearSolveKernel,
        matrix_pattern: StructuralPattern,
        span: rumoca_core::Span,
    },
}

#[derive(Clone)]
struct PreparedAffineLoadAdjustment {
    op_position: usize,
    strides: Vec<i128>,
}

struct ComputeNodeEvalRequest<'a> {
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    context: RowEvalContext<'a>,
    out: &'a mut [f64],
    scratch: &'a mut RowEvalScratch,
    block_label: &'static str,
    output_range: Option<std::ops::Range<usize>>,
}

struct PreparedMatMulInput<'a> {
    lhs_ops: &'a [LinearOp],
    lhs_start: u32,
    rhs_ops: &'a [LinearOp],
    rhs_start: u32,
    m: usize,
    k: usize,
    n: usize,
    lhs_pattern: &'a StructuralPattern,
    rhs_pattern: &'a StructuralPattern,
    span: rumoca_core::Span,
}

/// A compute block only evaluates its nodes' outputs and exposes no target
/// query, so its scalar programs derive evaluation facts alone: deriving the
/// per-output assignment certificates of a residual row would cost one
/// materialized program per output of every tensor row, and nothing reads
/// them.
fn prepared_scalar_programs(
    block: &ScalarProgramBlock,
    output_cursor: usize,
) -> Result<(PreparedComputeNode, usize), EvalSolveError> {
    let output_indices =
        scalar_program_output_indices(block, output_cursor, "prepared scalar programs")?;
    let next_output_cursor =
        scalar_program_output_count(block, output_cursor, "prepared scalar programs")?;
    let placed = ScalarProgramBlock::with_output_indices(
        block.programs().to_vec(),
        block.program_spans().to_vec(),
        output_indices,
    )?;
    Ok((
        PreparedComputeNode::ScalarPrograms(Box::new(PreparedScalarProgramBlock::with_facts(
            placed,
            construction::RowFacts::Evaluation,
        )?)),
        next_output_cursor,
    ))
}

fn prepared_matmul(
    input: PreparedMatMulInput<'_>,
    output_cursor: usize,
) -> Result<(PreparedComputeNode, usize), EvalSolveError> {
    let PreparedMatMulInput {
        lhs_ops,
        lhs_start,
        rhs_ops,
        rhs_start,
        m,
        k,
        n,
        lhs_pattern,
        rhs_pattern,
        span,
    } = input;
    let setup_op_count = checked_prepared_sum(
        lhs_ops.len(),
        rhs_ops.len(),
        "prepared matmul setup op count",
        Some(span),
    )?;
    let mut setup_ops =
        prepared_vec_with_capacity(setup_op_count, "prepared matmul setup op count", Some(span))?;
    setup_ops.extend_from_slice(lhs_ops);
    setup_ops.extend_from_slice(rhs_ops);
    let lhs_len = checked_product(m, k, "prepared matmul lhs", span)?;
    let rhs_len = checked_product(k, n, "prepared matmul rhs", span)?;
    let output_len = checked_product(m, n, "prepared matmul output", span)?;
    let next_output_cursor =
        checked_contiguous_output_count(output_cursor, output_len, "prepared matmul output", span)?;
    let kernel = select_matmul_kernel(m, k, n, lhs_pattern, rhs_pattern).map_err(|err| {
        EvalSolveError::ShapeContract {
            message: format!("prepared MatMul tensor policy failed: {err}"),
            span: Some(span),
        }
    })?;
    Ok((
        PreparedComputeNode::MatMul {
            setup: PreparedLinearOps::new(setup_ops)?,
            lhs_start,
            rhs_start,
            output_start: output_cursor,
            lhs_len,
            rhs_len,
            output_len,
            m,
            k,
            n,
            kernel,
            lhs_pattern: lhs_pattern.clone(),
            rhs_pattern: rhs_pattern.clone(),
        },
        next_output_cursor,
    ))
}

fn prepared_linsolve(
    setup_ops: &[LinearOp],
    matrix_start: u32,
    rhs_start: u32,
    n: usize,
    matrix_pattern: &StructuralPattern,
    span: rumoca_core::Span,
    output_cursor: usize,
) -> Result<(PreparedComputeNode, usize), EvalSolveError> {
    let matrix_len = checked_product(n, n, "prepared linsolve matrix", span)?;
    let next_output_cursor =
        checked_contiguous_output_count(output_cursor, n, "prepared linsolve output", span)?;
    let kernel = select_linear_solve_kernel(n, matrix_pattern).map_err(|error| {
        EvalSolveError::ShapeContract {
            message: format!("prepared LinSolve policy failed: {error}"),
            span: Some(span),
        }
    })?;
    Ok((
        PreparedComputeNode::LinSolve {
            setup: PreparedLinearOps::new(setup_ops.to_vec())?,
            matrix_start,
            rhs_start,
            output_start: output_cursor,
            matrix_len,
            n,
            kernel,
            matrix_pattern: matrix_pattern.clone(),
            span,
        },
        next_output_cursor,
    ))
}

fn prepared_affine(
    domain: &StructuredIndexDomain,
    output_map: &TensorOutputMap,
    base_ops: &[LinearOp],
    load_strides: &[AffineStencilLoadStride],
    const_strides: &[AffineStencilConstStride],
    span: rumoca_core::Span,
    output_cursor: usize,
) -> Result<(PreparedComputeNode, usize), EvalSolveError> {
    validate_affine_stride_metadata(
        domain,
        base_ops,
        load_strides,
        const_strides,
        "prepared affine",
        span,
    )?;
    let scalar_count = prepared_domain_scalar_count(domain, span)?;
    let extents = prepared_domain_extents(domain, span)?;
    let ordinal_strides = prepared_domain_ordinal_strides(domain, span)?;
    let output_count = tensor_output_count(domain, output_map, "prepared affine", span)?;
    let next_output_cursor = output_cursor.max(output_count);
    let output_strides = prepared_output_strides(output_map, domain.binders.len(), span)?;
    let load_adjustments =
        prepared_load_adjustments(load_strides, base_ops.len(), domain.binders.len(), span)?;
    let const_adjustments =
        prepared_const_adjustments(const_strides, base_ops.len(), domain.binders.len(), span)?;
    let requirements = if scalar_count == 0 {
        RowInputRequirements::default()
    } else {
        prepared_affine_requirements(base_ops, &load_adjustments, &extents, span)?
    };
    let contiguous_output_range = prepared_affine_contiguous_output_range(
        output_map.start,
        scalar_count,
        &extents,
        &ordinal_strides,
        &output_strides,
    );
    Ok((
        PreparedComputeNode::Affine {
            program: PreparedLinearOps::new_with_requirements(base_ops.to_vec(), requirements)?,
            scalar_count,
            extents,
            ordinal_strides,
            output_start: output_map.start,
            output_strides,
            load_adjustments,
            const_adjustments,
            contiguous_output_range,
            span,
            requirements,
        },
        next_output_cursor,
    ))
}

fn prepared_domain_extents(
    domain: &StructuredIndexDomain,
    span: rumoca_core::Span,
) -> Result<Vec<usize>, EvalSolveError> {
    domain
        .extents()
        .map_err(|err| prepared_domain_error(err, span))
}

fn prepared_domain_ordinal_strides(
    domain: &StructuredIndexDomain,
    span: rumoca_core::Span,
) -> Result<Vec<usize>, EvalSolveError> {
    domain
        .ordinal_strides()
        .map_err(|err| prepared_domain_error(err, span))
}

fn prepared_domain_error(
    error: rumoca_core::StructuredIndexDomainError,
    span: rumoca_core::Span,
) -> EvalSolveError {
    EvalSolveError::ShapeContract {
        message: format!("prepared affine structured index domain is invalid: {error}"),
        span: Some(span),
    }
}

fn prepared_output_strides(
    output_map: &TensorOutputMap,
    rank: usize,
    span: rumoca_core::Span,
) -> Result<Vec<i128>, EvalSolveError> {
    let mut strides = vec![0i128; rank];
    for term in &output_map.strides {
        let Some(stride) = strides.get_mut(term.dimension) else {
            return Err(prepared_affine_dimension_error(
                "output",
                term.dimension,
                rank,
                span,
            ));
        };
        *stride = stride.checked_add(term.stride as i128).ok_or_else(|| {
            prepared_affine_arithmetic_error("output stride accumulation overflows", span)
        })?;
    }
    Ok(strides)
}

fn prepared_load_adjustments(
    load_strides: &[AffineStencilLoadStride],
    op_count: usize,
    rank: usize,
    span: rumoca_core::Span,
) -> Result<Vec<PreparedAffineLoadAdjustment>, EvalSolveError> {
    let mut by_op = vec![None::<Vec<i128>>; op_count];
    for load_stride in load_strides {
        let Some(strides) = by_op.get_mut(load_stride.op_position) else {
            return Err(prepared_affine_op_error(
                "load",
                load_stride.op_position,
                op_count,
                span,
            ));
        };
        let strides = strides.get_or_insert_with(|| vec![0i128; rank]);
        for term in &load_stride.terms {
            let Some(stride) = strides.get_mut(term.dimension) else {
                return Err(prepared_affine_dimension_error(
                    "load",
                    term.dimension,
                    rank,
                    span,
                ));
            };
            *stride = stride.checked_add(term.stride as i128).ok_or_else(|| {
                prepared_affine_arithmetic_error("load stride accumulation overflows", span)
            })?;
        }
    }
    Ok(by_op
        .into_iter()
        .enumerate()
        .filter_map(|(op_position, strides)| {
            strides.map(|strides| PreparedAffineLoadAdjustment {
                op_position,
                strides,
            })
        })
        .collect())
}

fn prepared_const_adjustments(
    const_strides: &[AffineStencilConstStride],
    op_count: usize,
    rank: usize,
    span: rumoca_core::Span,
) -> Result<Vec<PreparedAffineConstAdjustment>, EvalSolveError> {
    let mut by_op = vec![None::<Vec<f64>>; op_count];
    for const_stride in const_strides {
        let Some(strides) = by_op.get_mut(const_stride.op_position) else {
            return Err(prepared_affine_op_error(
                "constant",
                const_stride.op_position,
                op_count,
                span,
            ));
        };
        let strides = strides.get_or_insert_with(|| vec![0.0; rank]);
        for term in &const_stride.terms {
            let Some(stride) = strides.get_mut(term.dimension) else {
                return Err(prepared_affine_dimension_error(
                    "constant",
                    term.dimension,
                    rank,
                    span,
                ));
            };
            *stride += term.stride;
            if !stride.is_finite() {
                return Err(prepared_affine_arithmetic_error(
                    "constant stride accumulation is non-finite",
                    span,
                ));
            }
        }
    }
    Ok(by_op
        .into_iter()
        .enumerate()
        .filter_map(|(op_position, strides)| {
            strides.map(|strides| PreparedAffineConstAdjustment {
                op_position,
                strides,
            })
        })
        .collect())
}

fn prepared_affine_requirements(
    base_ops: &[LinearOp],
    adjustments: &[PreparedAffineLoadAdjustment],
    extents: &[usize],
    span: rumoca_core::Span,
) -> Result<RowInputRequirements, EvalSolveError> {
    let mut requirements = row_input_requirements(base_ops)?;
    for adjustment in adjustments {
        let Some(op) = base_ops.get(adjustment.op_position) else {
            return Err(prepared_affine_op_error(
                "load",
                adjustment.op_position,
                base_ops.len(),
                span,
            ));
        };
        let (requirements_len, base_index) = match *op {
            LinearOp::LoadY { index, .. } => (&mut requirements.y_len, index),
            LinearOp::LoadP { index, .. } => (&mut requirements.p_len, index),
            LinearOp::LoadSeed { index, .. } => (&mut requirements.seed_len, index),
            _ => {
                return Err(prepared_affine_arithmetic_error(
                    "load adjustment does not target LoadY, LoadP, or LoadSeed",
                    span,
                ));
            }
        };
        let (_, maximum) =
            prepared_affine_index_bounds(base_index, &adjustment.strides, extents, span)?;
        let required = maximum.checked_add(1).ok_or_else(|| {
            prepared_affine_arithmetic_error("affine input requirement overflows", span)
        })?;
        *requirements_len = (*requirements_len).max(required);
    }
    Ok(requirements)
}

fn prepared_affine_index_bounds(
    base_index: usize,
    strides: &[i128],
    extents: &[usize],
    span: rumoca_core::Span,
) -> Result<(usize, usize), EvalSolveError> {
    let start = i128::try_from(base_index)
        .map_err(|_| prepared_affine_arithmetic_error("base input index overflows", span))?;
    let mut minimum = start;
    let mut maximum = start;
    for (stride, extent) in strides.iter().copied().zip(extents.iter().copied()) {
        let last_position = i128::try_from(extent.saturating_sub(1))
            .map_err(|_| prepared_affine_arithmetic_error("domain extent overflows", span))?;
        let offset = last_position
            .checked_mul(stride)
            .ok_or_else(|| prepared_affine_arithmetic_error("input stride overflows", span))?;
        if offset < 0 {
            minimum = minimum.checked_add(offset).ok_or_else(|| {
                prepared_affine_arithmetic_error("minimum input index overflows", span)
            })?;
        } else {
            maximum = maximum.checked_add(offset).ok_or_else(|| {
                prepared_affine_arithmetic_error("maximum input index overflows", span)
            })?;
        }
    }
    if minimum < 0 {
        return Err(EvalSolveError::Scalarization {
            message: format!("prepared affine output produced negative load index {minimum}"),
            span: Some(span),
        });
    }
    let minimum = usize::try_from(minimum)
        .map_err(|_| prepared_affine_arithmetic_error("minimum input index overflows", span))?;
    let maximum = usize::try_from(maximum)
        .map_err(|_| prepared_affine_arithmetic_error("maximum input index overflows", span))?;
    Ok((minimum, maximum))
}

fn prepared_affine_contiguous_output_range(
    output_start: usize,
    scalar_count: usize,
    extents: &[usize],
    ordinal_strides: &[usize],
    output_strides: &[i128],
) -> Option<(usize, usize)> {
    if scalar_count == 0 {
        return None;
    }
    let dense = extents
        .iter()
        .copied()
        .zip(ordinal_strides.iter().copied())
        .zip(output_strides.iter().copied())
        .all(|((extent, ordinal_stride), output_stride)| {
            extent <= 1 || i128::try_from(ordinal_stride) == Ok(output_stride)
        });
    dense.then_some((output_start, scalar_count))
}

fn prepared_affine_dimension_error(
    kind: &'static str,
    dimension: usize,
    rank: usize,
    span: rumoca_core::Span,
) -> EvalSolveError {
    EvalSolveError::ShapeContract {
        message: format!(
            "prepared affine {kind} stride dimension {dimension} is outside domain rank {rank}"
        ),
        span: Some(span),
    }
}

fn prepared_affine_op_error(
    kind: &'static str,
    op_position: usize,
    op_count: usize,
    span: rumoca_core::Span,
) -> EvalSolveError {
    EvalSolveError::ShapeContract {
        message: format!(
            "prepared affine {kind} stride operation {op_position} is outside {op_count} operations"
        ),
        span: Some(span),
    }
}

fn prepared_affine_arithmetic_error(
    message: &'static str,
    span: rumoca_core::Span,
) -> EvalSolveError {
    EvalSolveError::ShapeContract {
        message: format!("prepared affine {message}"),
        span: Some(span),
    }
}

impl PreparedComputeNode {
    fn new_at_output_cursor(
        node: &ComputeNode,
        output_cursor: usize,
    ) -> Result<(Self, usize), EvalSolveError> {
        Ok(match node {
            ComputeNode::ScalarPrograms(block) => prepared_scalar_programs(block, output_cursor)?,
            ComputeNode::MatMul {
                lhs_ops,
                lhs_start,
                rhs_ops,
                rhs_start,
                m,
                k,
                n,
                lhs_pattern,
                rhs_pattern,
                span,
                ..
            } => prepared_matmul(
                PreparedMatMulInput {
                    lhs_ops,
                    lhs_start: *lhs_start,
                    rhs_ops,
                    rhs_start: *rhs_start,
                    m: *m,
                    k: *k,
                    n: *n,
                    lhs_pattern,
                    rhs_pattern,
                    span: *span,
                },
                output_cursor,
            )?,
            ComputeNode::LinSolve {
                setup_ops,
                matrix_start,
                rhs_start,
                n,
                matrix_pattern,
                span,
                ..
            } => prepared_linsolve(
                setup_ops,
                *matrix_start,
                *rhs_start,
                *n,
                matrix_pattern,
                *span,
                output_cursor,
            )?,
            ComputeNode::Map {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                span,
                ..
            }
            | ComputeNode::AffineStencil {
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                span,
                ..
            } => prepared_affine(
                domain,
                output_map,
                base_ops,
                load_strides,
                const_strides,
                *span,
                output_cursor,
            )?,
        })
    }

    fn requirements(&self) -> RowInputRequirements {
        match self {
            Self::ScalarPrograms(block) => block.requirements(),
            Self::Affine { requirements, .. } => *requirements,
            Self::MatMul { setup, .. } | Self::LinSolve { setup, .. } => setup.requirements,
        }
    }

    fn contiguous_output_range_covers(&self, start: usize, end: usize) -> bool {
        let Some((node_start, node_len)) = self.contiguous_output_range() else {
            return false;
        };
        let Some(node_end) = node_start.checked_add(node_len) else {
            return false;
        };
        start >= node_start && end <= node_end
    }

    fn contiguous_output_range(&self) -> Option<(usize, usize)> {
        match self {
            Self::MatMul {
                output_start,
                output_len,
                ..
            } => Some((*output_start, *output_len)),
            Self::LinSolve {
                output_start, n, ..
            } => Some((*output_start, *n)),
            Self::Affine {
                contiguous_output_range,
                ..
            } => *contiguous_output_range,
            Self::ScalarPrograms(_) => None,
        }
    }

    fn eval_into(&self, request: ComputeNodeEvalRequest<'_>) -> Result<(), EvalSolveError> {
        let ComputeNodeEvalRequest {
            y,
            p,
            t,
            context,
            out,
            scratch,
            block_label,
            output_range,
        } = request;
        match self {
            Self::ScalarPrograms(block) => {
                block.eval_rows_unchecked(y, p, t, context, out, scratch)
            }
            Self::Affine { .. } => {
                eval_prepared_affine_node(self, (y, p, t), context, out, scratch, output_range)
            }
            Self::MatMul {
                setup,
                lhs_start,
                rhs_start,
                output_start,
                lhs_len,
                rhs_len,
                output_len,
                m,
                k,
                n,
                kernel,
                lhs_pattern,
                rhs_pattern,
            } => {
                setup.eval(y, p, t, context, scratch)?;
                ensure_register_range(&scratch.regs, "read", *lhs_start, *lhs_len)?;
                ensure_register_range(&scratch.regs, "read", *rhs_start, *rhs_len)?;
                let output_end = output_start.checked_add(*output_len).ok_or_else(|| {
                    invalid_prepared_row("prepared matmul output range overflows")
                })?;
                eval_matmul_with_policy(
                    &scratch.regs,
                    MatMulEvalSpec {
                        lhs_start: *lhs_start as usize,
                        rhs_start: *rhs_start as usize,
                        m: *m,
                        k: *k,
                        n: *n,
                        kernel: *kernel,
                        lhs_pattern,
                        rhs_pattern,
                    },
                    &mut out[*output_start..output_end],
                )
            }
            Self::LinSolve {
                setup,
                matrix_start,
                rhs_start,
                output_start,
                matrix_len,
                n,
                kernel,
                matrix_pattern,
                span,
            } => {
                setup.eval(y, p, t, context, scratch)?;
                ensure_register_range(&scratch.regs, "read", *matrix_start, *matrix_len)?;
                ensure_register_range(&scratch.regs, "read", *rhs_start, *n)?;
                let output_end = output_start.checked_add(*n).ok_or_else(|| {
                    invalid_prepared_row("prepared linsolve output range overflows")
                })?;
                solve_all_unchecked(
                    &scratch.regs,
                    *matrix_start,
                    *rhs_start,
                    *n,
                    *kernel,
                    Some(matrix_pattern),
                    &mut out[*output_start..output_end],
                )
                .map_err(|error| {
                    tracing::debug!(
                        target: "rumoca_eval_solve::linsolve",
                        label = block_label,
                        output_start,
                        size = n,
                        matrix = ?&scratch.regs[*matrix_start as usize
                            ..*matrix_start as usize + *matrix_len],
                        rhs = ?&scratch.regs[*rhs_start as usize..*rhs_start as usize + *n],
                        span = ?span,
                        "prepared linear solve failed"
                    );
                    error.with_source_span(Some(*span))
                })
            }
        }
    }
}

/// The parameter slots keying `program`'s certified parameter-static solver-Y
/// gradient (SPEC_0043), as [`PreparedScalarProgramBlock::parameter_static_y_gradient_params`]
/// records it per row; `None` when the gradient is not certified invariant
/// under solver Y and time.
#[must_use]
pub fn parameter_static_y_gradient_params(
    program: &[rumoca_ir_solve::LinearOp],
) -> Option<Vec<usize>> {
    parameter_static_y_gradient(program).then(|| row_parameter_indices(program))
}
