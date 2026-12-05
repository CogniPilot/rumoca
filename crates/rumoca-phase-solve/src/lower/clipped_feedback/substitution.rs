//! Substitute each causal assignment as an offset and a slope in the tear
//! coordinate. The clip must enclose the entire remaining feedback equation.
use super::arithmetic::{Arithmetic, Expr};
use rumoca_ir_solve::{AlgebraicProjectionBlock, BinaryOp, BlockTearing, LinearOp, Reg, UnaryOp};
use std::collections::HashMap;

#[derive(Clone, Copy)]
struct Form {
    offset: Reg,
    slope: Reg,
    clipped: bool,
}

struct Substitution<'a, F> {
    arithmetic: Arithmetic,
    coordinates: HashMap<usize, Option<Form>>,
    zero: Reg,
    bounds: &'a F,
}

pub(super) fn reduce<'a>(
    block: &AlgebraicProjectionBlock,
    tear: &BlockTearing,
    program: impl Fn(&usize) -> Option<&'a [LinearOp]>,
    bounds: &impl Fn(Expr) -> Option<(bool, bool)>,
) -> Option<Vec<LinearOp>> {
    let mut arithmetic = Arithmetic::default();
    let zero = arithmetic.number(0.)?;
    let one = arithmetic.number(1.)?;
    let mut sub = Substitution {
        arithmetic,
        zero,
        bounds,
        coordinates: block.y_indices.iter().map(|&y| (y, None)).collect(),
    };
    let target = tear.tear_y_indices[0];
    sub.coordinates.insert(
        target,
        Some(Form {
            offset: zero,
            slope: one,
            clipped: false,
        }),
    );
    for step in &tear.causal_steps {
        let value = sub.assignment(program(&step.row)?, step.y_index)?;
        if value.clipped {
            return None;
        }
        sub.coordinates.insert(step.y_index, Some(value));
    }
    let root = sub.assignment(program(&tear.residual_rows[0])?, target)?;
    if !root.clipped {
        return None;
    }
    // x=max(0,A+s*x) has a unique root when 1-s>0. Its positive
    // branch is A/(1-s); its inactive branch returns exactly zero.
    if !sub.arithmetic.literal(root.slope).is_some_and(|s| s < 1.)
        && !sub.arithmetic.sign(root.slope, bounds).nonpositive()
    {
        return None;
    }
    let numerator = sub.arithmetic.binary(BinaryOp::Max, zero, root.offset)?;
    let denominator = sub.arithmetic.binary(BinaryOp::Sub, one, root.slope)?;
    let result = sub
        .arithmetic
        .binary(BinaryOp::Div, numerator, denominator)?;
    sub.arithmetic.emit(result, target)
}

impl<F: Fn(Expr) -> Option<(bool, bool)>> Substitution<'_, F> {
    fn constant(&self, offset: Reg) -> Form {
        Form {
            offset,
            slope: self.zero,
            clipped: false,
        }
    }

    fn assignment(&mut self, program: &[LinearOp], target: usize) -> Option<Form> {
        let [
            body @ ..,
            LinearOp::Binary {
                dst,
                op: BinaryOp::Sub,
                lhs,
                rhs,
            },
            LinearOp::StoreOutput { src },
        ] = program
        else {
            return None;
        };
        if dst != src {
            return None;
        }
        let mut registers = HashMap::<Reg, Option<Form>>::new();
        let mut direct_target = None;
        for op in body {
            if let LinearOp::LoadY { dst, index } = op
                && dst == lhs
            {
                direct_target = Some(*index);
            }
            let (dst, value) = self.instruction(op, &registers)?;
            // Only direct SSA programs are supported. Reused storage requires
            // a register-version proof for the residual's target load.
            if registers.insert(dst, value).is_some() {
                return None;
            }
        }
        if direct_target != Some(target) {
            return None;
        }
        registers.get(rhs).copied().flatten()
    }
    fn instruction(
        &mut self,
        op: &LinearOp,
        registers: &HashMap<Reg, Option<Form>>,
    ) -> Option<(Reg, Option<Form>)> {
        Some(match *op {
            LinearOp::LoadY { dst, index } => {
                let value = if let Some(form) = self.coordinates.get(&index) {
                    *form
                } else {
                    let r = self.arithmetic.push(Expr::Y(index))?;
                    Some(self.constant(r))
                };
                (dst, value)
            }
            LinearOp::LoadP { dst, index } => {
                let r = self.arithmetic.push(Expr::P(index))?;
                (dst, Some(self.constant(r)))
            }
            LinearOp::LoadTime { dst } => {
                let r = self.arithmetic.push(Expr::Time)?;
                (dst, Some(self.constant(r)))
            }
            LinearOp::Const { dst, value } => {
                let r = self.arithmetic.number(value)?;
                (dst, Some(self.constant(r)))
            }
            LinearOp::Unary { dst, op, arg } => {
                let a = registers.get(&arg).copied().flatten()?;
                if a.clipped || a.slope != self.zero && op != UnaryOp::Neg {
                    return None;
                }
                let offset = self.arithmetic.push(Expr::Unary(op, a.offset))?;
                let slope = if a.slope == self.zero {
                    self.zero
                } else {
                    self.arithmetic.push(Expr::Unary(op, a.slope))?
                };
                (
                    dst,
                    Some(Form {
                        offset,
                        slope,
                        clipped: false,
                    }),
                )
            }
            LinearOp::Binary { dst, op, lhs, rhs } => {
                let a = registers.get(&lhs).copied().flatten()?;
                let b = registers.get(&rhs).copied().flatten()?;
                (dst, Some(self.combine(op, a, b)?))
            }
            _ => return None,
        })
    }

    fn combine(&mut self, op: BinaryOp, a: Form, b: Form) -> Option<Form> {
        use BinaryOp::*;
        if a.clipped || b.clipped {
            return None;
        }
        if op == Max {
            if a.offset == self.zero && a.slope == self.zero {
                return Some(Form { clipped: true, ..b });
            }
            if b.offset == self.zero && b.slope == self.zero {
                return Some(Form { clipped: true, ..a });
            }
            return None;
        }
        let z = self.zero;
        let ar = &mut self.arithmetic;
        let slope = match op {
            Add | Sub => ar.binary(op, a.slope, b.slope)?,
            Mul if a.slope == z => ar.binary(Mul, a.offset, b.slope)?,
            Mul if b.slope == z => ar.binary(Mul, a.slope, b.offset)?,
            Div if b.slope == z && ar.sign(b.offset, self.bounds).nonzero() => {
                ar.binary(Div, a.slope, b.offset)?
            }
            _ => return None,
        };
        Some(Form {
            offset: ar.binary(op, a.offset, b.offset)?,
            slope,
            clipped: false,
        })
    }
}
