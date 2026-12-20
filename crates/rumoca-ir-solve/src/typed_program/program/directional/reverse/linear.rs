//! Pointwise sums and products: the rules that need no primal value of the
//! operand they pull back to, so they apply where a fold's pass has no
//! value for its carry.

use super::*;

impl<'program> ReverseBuilder<'_, 'program> {
    /// `l ± r`: `λ` to `l`, and `±λ` to `r`.
    pub(super) fn pull_back_sum(
        &mut self,
        operator: SolveBinaryOperator,
        [lhs, rhs]: [SolveRegisterId; 2],
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        self.accumulate(lhs, cotangent, provenance)?;
        let to_rhs = if operator == SolveBinaryOperator::Subtract {
            self.builder
                .unary(SolveUnaryOperator::Negate, cotangent, provenance)?
        } else {
            cotangent
        };
        self.accumulate(rhs, to_rhs, provenance)
    }

    /// `l·r`: `λ·r` to `l` and `l·λ` to `r`, the directional terms in their
    /// order, each needing only the other operand's value.
    pub(super) fn pull_back_pointwise_product(
        &mut self,
        operands: [SolveRegisterId; 2],
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        for side in 0..2 {
            let operand = operands[side];
            if is_real(&self.type_of(operand)) && self.active[operand.index()] {
                self.pull_back_factor(
                    operand,
                    operands[1 - side],
                    side == 0,
                    cotangent,
                    provenance,
                )?;
            }
        }
        Ok(())
    }

    fn pull_back_factor(
        &mut self,
        operand: SolveRegisterId,
        other: SolveRegisterId,
        on_left: bool,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let other = self.value(other, provenance)?;
        let (lhs, rhs) = if on_left {
            (cotangent, other)
        } else {
            (other, cotangent)
        };
        let contribution =
            self.builder
                .binary(SolveBinaryOperator::Multiply, lhs, rhs, provenance)?;
        let contribution = self.zero_guard(contribution, cotangent, provenance)?;
        self.accumulate(operand, contribution, provenance)
    }
}
