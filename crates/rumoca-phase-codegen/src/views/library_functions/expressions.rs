//! Typed expressions and one-based indexing of rectangular values.

use crate::CodegenError;
use rumoca_core::{
    ArrayConstructor, BuiltinFunction as Builtin, Expression as Expr, Literal, OpBinary, OpUnary,
    Reference, Span, Subscript,
};
use serde::Serialize;

use super::{Axis, Checked, ExtentOp, Role, Scalar, Scope, by_value, calls::Argument, unsupported};

#[derive(Serialize)]
pub(super) struct Value {
    pub(super) scalar: Scalar,
    pub(super) shape: Vec<Axis>,
    pub(super) op: Operation,
}

#[derive(Serialize)]
#[serde(tag = "kind")]
pub(super) enum Operation {
    Integer {
        value: i64,
    },
    Real {
        bits: u64,
    },
    Boolean {
        value: bool,
    },
    Read {
        slot: usize,
        indices: Vec<Value>,
    },
    Column {
        slot: usize,
        index: Box<Value>,
    },
    Window {
        slot: usize,
        first: Box<Value>,
        last: Box<Value>,
    },
    Vector {
        elements: Vec<Value>,
    },
    Extent {
        axis: Axis,
    },
    Cast {
        arg: Box<Value>,
    },
    Unary {
        operator: OpUnary,
        arg: Box<Value>,
    },
    PowerOfTwo {
        exponent: Box<Value>,
    },
    Binary {
        operator: OpBinary,
        left: Box<Value>,
        right: Box<Value>,
    },
    Select {
        condition: Box<Value>,
        yes: Box<Value>,
        no: Box<Value>,
    },
    Intrinsic {
        function: Builtin,
        args: Vec<Value>,
    },
    Call {
        index: usize,
        dimensions: Vec<Axis>,
        args: Vec<Argument>,
    },
}

impl Value {
    pub(super) fn literal_vector(&self) -> bool {
        matches!(&self.op, Operation::Vector { elements } if elements.iter().all(|v|
            matches!(v.op, Operation::Real { .. } | Operation::Integer { .. } | Operation::Boolean { .. })
        ))
    }

    /// A unit-stride range can be represented by a half-open range of
    /// predecessors even if its last index is i64::MAX. The lower endpoint
    /// must then exclude i64::MIN on every successful evaluation.
    pub(super) fn has_predecessor(&self) -> bool {
        match &self.op {
            Operation::Integer { value } => *value != i64::MIN,
            Operation::Extent { .. } => true,
            Operation::Binary {
                operator: OpBinary::Add,
                left,
                right,
            } => [left, right]
                .iter()
                .any(|term| matches!(term.op, Operation::Integer { value } if value > 0)),
            Operation::Intrinsic {
                function: Builtin::Max,
                args,
            } => args.iter().any(Self::has_predecessor),
            Operation::Intrinsic {
                function: Builtin::Min,
                args,
            } => args.iter().all(Self::has_predecessor),
            _ => false,
        }
    }

    fn new(scalar: Scalar, op: Operation) -> Self {
        Self {
            scalar,
            shape: Vec::new(),
            op,
        }
    }

    fn literal(literal: &Literal, at: Span) -> Checked<Self> {
        Ok(match *literal {
            Literal::Integer(value) => Self::new(Scalar::Integer, Operation::Integer { value }),
            Literal::Real(x) if x.is_finite() => {
                Self::new(Scalar::Real, Operation::Real { bits: x.to_bits() })
            }
            Literal::Boolean(value) => Self::new(Scalar::Boolean, Operation::Boolean { value }),
            _ => return Err(unsupported(at, "literal")),
        })
    }

    pub(super) fn expect(self, scalar: Scalar, at: Span) -> Checked<Self> {
        if !self.shape.is_empty() {
            return Err(unsupported(at, "expected-scalar"));
        }
        if scalar == Scalar::Real
            && let Operation::Integer { value } = self.op
        {
            return Self::literal(&Literal::Real(value as f64), at);
        }
        match (self.scalar, scalar) {
            (Scalar::Integer, Scalar::Real) => Ok(Self::new(
                scalar,
                Operation::Cast {
                    arg: Box::new(self),
                },
            )),
            (a, b) if a == b => Ok(self),
            _ => Err(unsupported(at, "scalar-conversion")),
        }
    }

    fn common(&self, other: &Self, at: Span) -> Checked<Scalar> {
        match (self.scalar, other.scalar) {
            (a, b) if a == b => Ok(a),
            (Scalar::Real, Scalar::Integer) | (Scalar::Integer, Scalar::Real) => Ok(Scalar::Real),
            _ => Err(unsupported(at, "incompatible-operands")),
        }
    }

    fn unary(self, operator: &OpUnary, at: Span) -> Checked<Self> {
        if !self.shape.is_empty() {
            return Err(unsupported(at, "unary-array"));
        }
        match (operator, self.scalar) {
            (OpUnary::Not, Scalar::Boolean)
            | (OpUnary::Minus | OpUnary::Plus, Scalar::Real | Scalar::Integer) => Ok(Self::new(
                self.scalar,
                Operation::Unary {
                    operator: operator.clone(),
                    arg: Box::new(self),
                },
            )),
            _ => Err(unsupported(at, "unary-operation")),
        }
    }

    fn binary(self, operator: &OpBinary, rhs: Self, at: Span) -> Checked<Self> {
        use OpBinary::{Add, And, Div, Eq, Exp, Ge, Gt, Le, Lt, Mul, Neq, Or, Sub};
        let common = self.common(&rhs, at)?;
        let numeric = common != Scalar::Boolean;
        if matches!(operator, Exp)
            && self.shape.is_empty()
            && rhs.shape.is_empty()
            && rhs.scalar == Scalar::Integer
            && (matches!(self.op, Operation::Integer { value: 2 })
                || matches!(self.op, Operation::Real { bits } if bits == 2.0_f64.to_bits()))
        {
            return Ok(Self::new(
                Scalar::Real,
                Operation::PowerOfTwo {
                    exponent: Box::new(rhs),
                },
            ));
        }
        let (operand, result) = match operator {
            Add | Sub | Mul if numeric => (common, common),
            Div if numeric => (Scalar::Real, Scalar::Real),
            Exp if numeric && rhs.scalar == Scalar::Real => (Scalar::Real, Scalar::Real),
            Lt | Le | Gt | Ge if numeric => (common, Scalar::Boolean),
            Eq | Neq => (common, Scalar::Boolean),
            And | Or if !numeric => (Scalar::Boolean, Scalar::Boolean),
            _ => return Err(unsupported(at, "binary-operation")),
        };
        Ok(Self::new(
            result,
            Operation::Binary {
                operator: operator.clone(),
                left: Box::new(self.expect(operand, at)?),
                right: Box::new(rhs.expect(operand, at)?),
            },
        ))
    }

    fn select(condition: Self, yes: Self, no: Self, at: Span) -> Checked<Self> {
        let result = yes.common(&no, at)?;
        let (yes, no) = if yes.shape.is_empty() {
            (yes.expect(result, at)?, no.expect(result, at)?)
        } else if yes.shape == no.shape && by_value(&yes.shape) && yes.scalar == no.scalar {
            (yes, no)
        } else {
            return Err(unsupported(at, "branch-shape"));
        };
        Ok(Self {
            scalar: result,
            shape: yes.shape.clone(),
            op: Operation::Select {
                condition: Box::new(condition.expect(Scalar::Boolean, at)?),
                yes: Box::new(yes),
                no: Box::new(no),
            },
        })
    }

    fn vector(elements: Vec<Self>, at: Span) -> Checked<Self> {
        let first = elements
            .first()
            .ok_or_else(|| unsupported(at, "empty-vector"))?;
        let mut scalar = first.scalar;
        for item in &elements {
            if first.common(item, at)? == Scalar::Real {
                scalar = Scalar::Real;
            }
        }
        let shape = vec![Axis::Fixed(elements.len())];
        let elements = elements
            .into_iter()
            .map(|v| v.expect(scalar, at))
            .collect::<Checked<_>>()?;
        Ok(Self {
            scalar,
            shape,
            op: Operation::Vector { elements },
        })
    }
}

impl Scope<'_, '_> {
    pub(super) fn axis(&mut self, sub: &Subscript, role: Role, at: Span) -> Checked<Axis> {
        let fixed = |n: i64| {
            usize::try_from(n)
                .map(Axis::Fixed)
                .map_err(|_| unsupported(at, "negative-extent"))
        };
        match sub {
            Subscript::Colon { .. } if role == Role::Input => {
                let index = self.dimensions;
                self.dimensions += 1;
                Ok(Axis::Parameter(index))
            }
            Subscript::Index { value, .. } => fixed(*value),
            Subscript::Expr { expr, .. } => self.extent(expr, at),
            _ => Err(unsupported(at, "unbound-extent")),
        }
    }

    fn extent(&self, expr: &Expr, at: Span) -> Checked<Axis> {
        let binary = |op, lhs, rhs| {
            Ok(Axis::Binary(
                op,
                Box::new([self.extent(lhs, at)?, self.extent(rhs, at)?]),
            ))
        };
        match expr {
            Expr::BuiltinCall {
                function: Builtin::Size,
                args,
                ..
            } => self.size(args, at),
            Expr::BuiltinCall {
                function: Builtin::Min,
                args,
                ..
            } if args.len() == 2 => binary(ExtentOp::Min, &args[0], &args[1]),
            Expr::BuiltinCall {
                function: Builtin::Div,
                args,
                ..
            } if args.len() == 2 => binary(ExtentOp::Div, &args[0], &args[1]),
            Expr::Binary { op, lhs, rhs, .. } => {
                let op = match op {
                    OpBinary::Add => ExtentOp::Add,
                    OpBinary::Sub => ExtentOp::Sub,
                    OpBinary::Mul => ExtentOp::Mul,
                    _ => return Err(unsupported(at, "extent-expression")),
                };
                binary(op, lhs, rhs)
            }
            Expr::Literal {
                value: Literal::Integer(n),
                ..
            } => usize::try_from(*n)
                .map(Axis::Fixed)
                .map_err(|_| unsupported(at, "negative-extent")),
            _ => Err(unsupported(at, "extent-expression")),
        }
    }

    fn size(&self, args: &[Expr], at: Span) -> Checked<Axis> {
        let [
            Expr::VarRef {
                name, subscripts, ..
            },
            Expr::Literal {
                value: Literal::Integer(n),
                ..
            },
        ] = args
        else {
            return Err(unsupported(at, "size-arguments"));
        };
        let axis = usize::try_from(*n).ok().and_then(|n| n.checked_sub(1));
        let slot = self.reference(name, subscripts, at)?;
        axis.and_then(|axis| self.slots[slot].shape.get(axis).cloned())
            .ok_or_else(|| unsupported(at, "size-axis"))
    }

    pub(super) fn reference(
        &self,
        name: &Reference,
        subs: &[Subscript],
        at: Span,
    ) -> Checked<usize> {
        if !subs.is_empty()
            || !name
                .component_ref()
                .is_some_and(|r| matches!(r.parts(), [part] if part.subs.is_empty()))
        {
            return Err(unsupported(at, "whole-value"));
        }
        self.find(name.target_def_id(), at)
    }

    pub(super) fn indices(
        &mut self,
        id: usize,
        subs: &[Subscript],
        at: Span,
    ) -> Checked<Vec<Value>> {
        if self.slots[id].shape.len() != subs.len() {
            return Err(unsupported(at, "index-rank"));
        }
        subs.iter().map(|sub| self.index(sub, at)).collect()
    }

    fn index(&mut self, sub: &Subscript, at: Span) -> Checked<Value> {
        match sub {
            Subscript::Index { value, .. } => Value::literal(&Literal::Integer(*value), at),
            Subscript::Expr { expr, .. } => self.expr(expr)?.expect(Scalar::Integer, at),
            _ => Err(unsupported(at, "index-slice")),
        }
    }

    fn load(&mut self, name: &Reference, subs: &[Subscript], at: Span) -> Checked<Value> {
        let id = self.reference(name, &[], at)?;
        let slot = self.read(id, at)?;
        let (storage, scalar) = (slot.storage, slot.scalar);
        if let ([_], [Subscript::Expr { expr, .. }]) = (slot.shape.as_slice(), subs)
            && let Expr::Range {
                start, step, end, ..
            } = expr.as_ref()
        {
            return self.window(storage, scalar, start, step.as_deref(), end, at);
        }
        if let ([rows, _], [Subscript::Colon { .. }, column]) = (slot.shape.as_slice(), subs) {
            return Ok(Value {
                scalar,
                shape: vec![rows.clone()],
                op: Operation::Column {
                    slot: storage,
                    index: Box::new(self.index(column, at)?),
                },
            });
        }
        let (shape, indices) = if subs.is_empty() {
            (slot.shape.clone(), Vec::new())
        } else {
            (Vec::new(), self.indices(id, subs, at)?)
        };
        Ok(Value {
            scalar,
            shape,
            op: Operation::Read {
                slot: storage,
                indices,
            },
        })
    }

    pub(super) fn expr(&mut self, expr: &Expr) -> Checked<Value> {
        let value = self.expression(expr)?;
        // An Integer literal may be widened to Real without executing any
        // checked arithmetic. An intermediate Integer result cannot.
        self.scalar_only &= value.shape.is_empty()
            && (value.scalar != Scalar::Integer || matches!(value.op, Operation::Integer { .. }));
        Ok(value)
    }

    fn expression(&mut self, expr: &Expr) -> Checked<Value> {
        match expr {
            Expr::Literal { value, span } => Value::literal(value, *span),
            Expr::Array {
                elements,
                kind: ArrayConstructor::Array,
                span,
            } => {
                let values = elements
                    .iter()
                    .map(|v| self.expr(v))
                    .collect::<Checked<_>>()?;
                Value::vector(values, *span)
            }
            Expr::VarRef {
                name,
                subscripts,
                span,
            } => self.load(name, subscripts, *span),
            Expr::Index {
                base,
                subscripts,
                span,
            } => {
                let Expr::VarRef {
                    name,
                    subscripts: inner,
                    ..
                } = &**base
                else {
                    return Err(unsupported(*span, "index-base"));
                };
                self.reference(name, inner, *span)?;
                self.load(name, subscripts, *span)
            }
            Expr::Unary { op, rhs, span } => self.expr(rhs)?.unary(op, *span),
            Expr::Binary { op, lhs, rhs, span } => {
                self.expr(lhs)?.binary(op, self.expr(rhs)?, *span)
            }
            Expr::If {
                branches,
                else_branch,
                span,
            } => {
                let mut result = self.expr(else_branch)?;
                for (test, yes) in branches.iter().rev() {
                    result = Value::select(self.expr(test)?, self.expr(yes)?, result, *span)?;
                }
                Ok(result)
            }
            Expr::BuiltinCall {
                function,
                args,
                span,
            } => self.builtin(function, args, *span),
            Expr::FunctionCall {
                name,
                args,
                is_constructor: false,
                span,
            } => self.call(name, args, *span),
            _ => Err(CodegenError::template(
                "unsupported-feature:library-function.expression",
            )),
        }
    }

    fn builtin(&mut self, function: &Builtin, args: &[Expr], at: Span) -> Checked<Value> {
        let (result, args) = match (function, args) {
            (Builtin::Size, _) => {
                return Ok(Value::new(
                    Scalar::Integer,
                    Operation::Extent {
                        axis: self.size(args, at)?,
                    },
                ));
            }
            (Builtin::Abs, [x]) => {
                let arg = self.expr(x)?;
                if arg.scalar == Scalar::Boolean || !arg.shape.is_empty() {
                    return Err(unsupported(at, "numeric-argument"));
                }
                (arg.scalar, vec![arg])
            }
            (Builtin::Sqrt | Builtin::Log | Builtin::Floor | Builtin::Ceil, [x]) => {
                (Scalar::Real, vec![self.expr(x)?.expect(Scalar::Real, at)?])
            }
            (Builtin::Integer, [x]) => (
                Scalar::Integer,
                vec![self.expr(x)?.expect(Scalar::Real, at)?],
            ),
            (Builtin::Div, [x, y]) => (
                Scalar::Integer,
                vec![
                    self.expr(x)?.expect(Scalar::Integer, at)?,
                    self.expr(y)?.expect(Scalar::Integer, at)?,
                ],
            ),
            (Builtin::Min | Builtin::Max, [x, y]) => {
                let (a, b) = (self.expr(x)?, self.expr(y)?);
                let ty = a.common(&b, at)?;
                if ty == Scalar::Boolean {
                    return Err(unsupported(at, "numeric-arguments"));
                }
                (ty, vec![a.expect(ty, at)?, b.expect(ty, at)?])
            }
            _ => return Err(unsupported(at, "builtin")),
        };
        Ok(Value::new(
            result,
            Operation::Intrinsic {
                function: *function,
                args,
            },
        ))
    }
}
