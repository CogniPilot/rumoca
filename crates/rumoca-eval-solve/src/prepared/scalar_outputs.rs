//! Output ownership and reverse differentiation for prepared scalar programs.

use super::{PreparedScalarProgramBlock, YGradientColumn, y_gradient_inputs};
use crate::{
    EvalSolveError, RowInputRequirements, record_solve_block_eval, validate_input_requirements,
    validate_output_len,
};
use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};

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
        self.reverse_component_y_gradient(row_idx, None, inputs, gradient, scratch)
    }

    /// Differentiate the final writer of one logical output, including an
    /// individual component of a ranged store. Returns false for an absent slot.
    pub fn reverse_output_y_gradient(
        &self,
        output: usize,
        inputs: &crate::reverse::ReverseInputs<'_>,
        gradient: &mut [f64],
        scratch: &mut crate::reverse::ReverseScratch,
    ) -> Result<bool, EvalSolveError> {
        self.reverse_outputs_y_gradient(&[(output, 1.0)], inputs, gradient, scratch)
    }

    /// Evaluate a weighted sum of output gradients with one primal tape.
    /// Absent outputs or different producing programs yield false without
    /// writing the gradient. Only a slot's final store owns its cotangent.
    pub fn reverse_outputs_y_gradient(
        &self,
        outputs: &[(usize, f64)],
        inputs: &crate::reverse::ReverseInputs<'_>,
        gradient: &mut [f64],
        scratch: &mut crate::reverse::ReverseScratch,
    ) -> Result<bool, EvalSolveError> {
        let Some(&(first, weight)) = outputs.first() else {
            return Ok(false);
        };
        let Some((row, offset)) = self.final_output_position(first) else {
            return Ok(false);
        };
        let mut weights =
            vec![0.0; self.row_outputs.offsets[row + 1] - self.row_outputs.offsets[row]];
        weights[offset] = weight;
        for &(slot, w) in &outputs[1..] {
            let Some((r, k)) = self.final_output_position(slot) else {
                return Ok(false);
            };
            if r != row {
                return Ok(false);
            }
            weights[k] += w;
        }
        self.reverse_component_y_gradient(row, Some(&weights), inputs, gradient, scratch)
    }

    fn final_output_position(&self, output: usize) -> Option<(usize, usize)> {
        let ordinal = self
            .block
            .output_indices()
            .iter()
            .rposition(|&slot| slot == output)?;
        let starts = &self.row_outputs.offsets;
        let row = starts.partition_point(|&start| start <= ordinal) - 1;
        Some((row, ordinal - starts[row]))
    }

    fn reverse_component_y_gradient(
        &self,
        row_idx: usize,
        weights: Option<&[f64]>,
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
        crate::reverse::reverse_y_component(
            &crate::reverse::ScalarVjpProgram {
                block: &self.block,
                row_registers: &self.row_registers,
                requirements,
            },
            row_idx,
            weights,
            inputs,
            gradient,
            scratch,
        )
    }
}
