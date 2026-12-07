use crate::{LinearOp, ScalarProgramBlock};

pub(crate) struct ProgramOutputBinding {
    pub program: usize,
    pub offset: usize,
    pub output_count: usize,
    pub logical_index: usize,
}

impl ScalarProgramBlock {
    /// Value of a single-output, finite literal with no other operations.
    /// Executing this row cannot read a coordinate, fail, or publish a side effect.
    #[must_use]
    pub fn finite_literal_output(&self, row: usize) -> Option<f64> {
        let (program, output) = self.output_position(row)?;
        match self.program(program)? {
            [
                LinearOp::Const { dst, value },
                LinearOp::StoreOutput { src },
            ] if output == 0 && dst == src && value.is_finite() => Some(*value),
            _ => None,
        }
    }

    /// Borrow the complete output pairing proved by this block's constructor.
    pub(crate) fn output_bindings(&self) -> impl Iterator<Item = ProgramOutputBinding> + '_ {
        self.programs()
            .iter()
            .enumerate()
            .flat_map(|(program, ops)| {
                let count = Self::program_output_count(ops);
                (0..count).map(move |offset| (program, offset, count))
            })
            .zip(self.data.output_placements.indices())
            .map(
                |((program, offset, output_count), logical_index)| ProgramOutputBinding {
                    program,
                    offset,
                    output_count,
                    logical_index,
                },
            )
    }
}
