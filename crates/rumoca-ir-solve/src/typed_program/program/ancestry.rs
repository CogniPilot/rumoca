//! Check the packed index tensors at their issuing typed call.

use super::literals::Literal;
use super::{SolveOperation, SolveRegisterId, TypedProgram};
use crate::{AncestryElimination, CompactPatternLayout, SolveValueKind};

impl TypedProgram {
    /// Prove the layout of two one-based Integer vector arguments at a call.
    /// The ordinals refer to ordinary value arguments. This proves neither
    /// that the callee performs elimination nor that its pivots will succeed.
    pub fn call_ancestry(
        &self,
        operation: usize,
        starts: usize,
        columns: usize,
    ) -> Option<AncestryElimination> {
        let SolveOperation::Call { arguments, .. } = self.operations().get(operation)?.operation()
        else {
            return None;
        };
        let offsets = *arguments.get(starts)?;
        let indices = *arguments.get(columns)?;
        let literals = self.literals_before(operation);
        let read = |register| self.index_vector(&literals, register);
        let layout = CompactPatternLayout::packed_square(read(offsets)?, read(indices)?)?;
        AncestryElimination::from_packed(layout)
    }

    fn index_vector(
        &self,
        literals: &[Option<Literal>],
        register: SolveRegisterId,
    ) -> Option<Box<[usize]>> {
        let [length] = self.register_types()[register.index()].dimensions() else {
            return None;
        };
        let Some(Literal::Table(elements)) = &literals[register.index()] else {
            return None;
        };
        if elements.len() != *length as usize {
            return None;
        }
        elements
            .iter()
            .map(|&element| {
                let SolveValueKind::Integer(value) = element else {
                    return None;
                };
                usize::try_from(value.checked_sub(1)?).ok()
            })
            .collect()
    }
}
