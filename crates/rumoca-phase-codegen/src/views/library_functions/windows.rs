//! The length of a contiguous window follows from its common origin.
//! Its position and whether it fits still depend on the call.

use rumoca_core::{Expression as Expr, Literal, OpBinary, Span};

use super::{Axis, Checked, Scalar, Scope, Value, expressions::Operation, unsupported};

fn origin(value: &Value) -> Option<(Option<usize>, i64)> {
    match &value.op {
        Operation::Integer { value } => Some((None, *value)),
        Operation::Read { slot, indices } if indices.is_empty() => Some((Some(*slot), 0)),
        Operation::Binary {
            operator,
            left,
            right,
        } => {
            let Operation::Integer { value } = right.op else {
                return None;
            };
            let (slot, offset) = origin(left)?;
            let shift = match operator {
                OpBinary::Add => offset.checked_add(value)?,
                OpBinary::Sub => offset.checked_sub(value)?,
                _ => return None,
            };
            Some((slot, shift))
        }
        _ => None,
    }
}

fn width(first: &Value, last: &Value) -> Option<Axis> {
    let (a, start) = origin(first)?;
    if let Some((b, end)) = origin(last) {
        if a != b || start > end {
            return None;
        }
        let count = usize::try_from(end.checked_sub(start)?.checked_add(1)?).ok()?;
        return Some(Axis::Fixed(count));
    }

    // For base+1 : base+size(x,k), transport x's checked axis including
    // zero length. No run-time index becomes a new shape parameter.
    let ((b, base), axis) = match &last.op {
        Operation::Extent { axis } => ((None, 0), axis),
        Operation::Binary {
            operator: OpBinary::Add,
            left,
            right,
        } => match (&left.op, &right.op) {
            (_, Operation::Extent { axis }) => (origin(left)?, axis),
            (Operation::Extent { axis }, _) => (origin(right)?, axis),
            _ => return None,
        },
        _ => return None,
    };
    (a == b && start == base.checked_add(1)?).then(|| axis.clone())
}

impl Scope<'_, '_> {
    pub(super) fn window(
        &mut self,
        slot: usize,
        scalar: Scalar,
        start: &Expr,
        step: Option<&Expr>,
        end: &Expr,
        at: Span,
    ) -> Checked<Value> {
        if !matches!(
            step,
            None | Some(Expr::Literal {
                value: Literal::Integer(1),
                ..
            })
        ) {
            return Err(unsupported(at, "window-stride"));
        }
        let first = self.expr(start)?.expect(Scalar::Integer, at)?;
        let last = self.expr(end)?.expect(Scalar::Integer, at)?;
        let axis = width(&first, &last).ok_or_else(|| unsupported(at, "window-width"))?;
        Ok(Value {
            scalar,
            shape: vec![axis],
            op: Operation::Window {
                slot,
                first: Box::new(first),
                last: Box::new(last),
            },
        })
    }
}
