//! MLS 3.7 §12.4.6: a function whose formal inputs are scalars, called with
//! array actuals, is applied element by element. A record-returning call of
//! that kind (`Modelica.ComplexMath.fromPolar(fill(r, m), phi)`) denotes a
//! vector of records, one call per element, so an equation it appears in is
//! stated element by element and then field by field like any record vector.

use super::Resolver;
use crate::errors::FlattenError;
use rumoca_core::{BuiltinFunction, DefId, Expression, OpBinary, OpUnary, Span, Subscript};

/// The leading extent of an actual argument, as far as this pass can tell.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Extent {
    /// A scalar value.
    Scalar,
    /// A one-dimensional array, with its length when it resolves here.
    Vector(Option<usize>),
    /// An array of two or more dimensions.
    Higher,
    /// Anything this pass does not classify.
    Unknown,
}

/// A vectorized record call: the record class its elements have, the number
/// of elements, and which actuals are indexed per element.
pub(super) struct VectorizedCall {
    pub(super) owner: DefId,
    pub(super) length: usize,
    vectorized: Vec<bool>,
}

impl Resolver<'_, '_, '_> {
    /// The vectorization of a call of record function `name` with `args`, or
    /// `None` for a call that is not vectorized (every formal a scalar and at
    /// least one actual a vector). A vectorized call whose length cannot be
    /// resolved in a model is refused rather than given a guessed length.
    pub(super) fn vectorized_record_call(
        &mut self,
        name: &rumoca_core::Reference,
        args: &[Expression],
        span: Span,
    ) -> Option<VectorizedCall> {
        if !self.scope.resolves_vectorized_calls() {
            return None;
        }
        let super::OperandType::Record(owner) = self.call_type(name) else {
            return None;
        };
        let def_id = name.component_ref()?.target_def_id();
        let function = self.catalog.classes.get(def_id)?;
        let formals: Vec<_> = function
            .components
            .values()
            .filter(|component| matches!(component.causality, rumoca_core::Causality::Input(_)))
            .collect();
        if args.len() > formals.len()
            || formals
                .iter()
                .any(|formal| !formal.shape.is_empty() || !formal.shape_expr.is_empty())
        {
            return None;
        }
        let extents: Vec<Extent> = args.iter().map(|arg| self.actual_extent(arg)).collect();
        let vectorized = extents
            .iter()
            .any(|extent| matches!(extent, Extent::Vector(_)));
        // A scalar formal given an array of two or more dimensions, or an
        // actual of unknown shape beside a vector one, is not expanded on a
        // guess: either could make each element call read the wrong value.
        let refusal = if extents.contains(&Extent::Higher) {
            Some("an actual of two or more dimensions for a scalar formal (MLS §12.4.6)")
        } else if vectorized && extents.contains(&Extent::Unknown) {
            Some(
                "an actual whose shape is not known at translation beside a vectorized one \
                 (MLS §12.4.6)",
            )
        } else {
            None
        };
        if let Some(reason) = refusal {
            self.error
                .get_or_insert(FlattenError::invalid_function_call_args(
                    name.as_str(),
                    reason,
                    span,
                ));
            return None;
        }
        if !vectorized {
            return None;
        }
        let lengths: Vec<usize> = extents
            .iter()
            .filter_map(|extent| match extent {
                Extent::Vector(length) => *length,
                _ => None,
            })
            .collect();
        let Some(&length) = lengths.first() else {
            self.error
                .get_or_insert(FlattenError::invalid_function_call_args(
                    name.as_str(),
                    "a vectorized record-returning call whose length is not known at translation \
                 (MLS §12.4.6)",
                    span,
                ));
            return None;
        };
        if lengths.iter().any(|other| *other != length) {
            self.error
                .get_or_insert(FlattenError::invalid_function_call_args(
                    name.as_str(),
                    "vectorized actuals of different lengths (MLS §12.4.6)",
                    span,
                ));
            return None;
        }
        Some(VectorizedCall {
            owner,
            length,
            vectorized: extents
                .iter()
                .map(|extent| matches!(extent, Extent::Vector(_)))
                .collect(),
        })
    }

    /// The element calls of a vectorized record call: the vectorized actuals
    /// take their element, the scalar actuals are passed unchanged.
    pub(super) fn vectorized_call_elements(
        &mut self,
        expression: &Expression,
        span: Span,
    ) -> Option<Vec<Expression>> {
        let Expression::FunctionCall {
            name,
            args,
            is_constructor,
            span: call_span,
        } = expression
        else {
            return None;
        };
        let call = self.vectorized_record_call(name, args, *call_span)?;
        Some(
            (1..=call.length)
                .map(|index| Expression::FunctionCall {
                    name: name.clone(),
                    args: args
                        .iter()
                        .zip(&call.vectorized)
                        .map(|(arg, vectorized)| {
                            if *vectorized {
                                self.element_of(arg, index, span)
                            } else {
                                arg.clone()
                            }
                        })
                        .collect(),
                    is_constructor: *is_constructor,
                    span: *call_span,
                })
                .collect(),
        )
    }

    fn actual_extent(&self, expression: &Expression) -> Extent {
        match expression {
            Expression::Literal { .. } => Extent::Scalar,
            Expression::Array {
                elements,
                kind: rumoca_core::ArrayConstructor::Array,
                ..
            } => {
                let inner: Vec<Extent> = elements
                    .iter()
                    .map(|element| self.actual_extent(element))
                    .collect();
                if inner.iter().all(|extent| *extent == Extent::Scalar) {
                    Extent::Vector(Some(elements.len()))
                } else if inner
                    .iter()
                    .any(|extent| matches!(extent, Extent::Vector(_) | Extent::Higher))
                {
                    Extent::Higher
                } else {
                    Extent::Unknown
                }
            }
            Expression::BuiltinCall {
                function: BuiltinFunction::Fill,
                args,
                ..
            } => match args.as_slice() {
                [_, count] => Extent::Vector(
                    self.integer(count)
                        .and_then(|count| usize::try_from(count).ok()),
                ),
                [_, _, _, ..] => Extent::Higher,
                _ => Extent::Unknown,
            },
            Expression::BuiltinCall { function, args, .. }
                if super::scalar_real_builtin(*function) && args.len() == 1 =>
            {
                self.actual_extent(&args[0])
            }
            Expression::VarRef {
                name, subscripts, ..
            } => match (
                self.scope.variable_dims(name.as_str()),
                subscripts.as_slice(),
            ) {
                (Some([]), []) => Extent::Scalar,
                // The built-in `time` (MLS §3.6.7) is no declared variable.
                (None, []) if name.as_str() == "time" => Extent::Scalar,
                (Some([length]), []) => {
                    Extent::Vector(usize::try_from(*length).ok().filter(|_| *length >= 0))
                }
                (Some([_, _, ..]), []) => Extent::Higher,
                (Some(dims), subscripts)
                    if subscripts.len() == dims.len()
                        && subscripts
                            .iter()
                            .all(|subscript| matches!(subscript, Subscript::Index { .. })) =>
                {
                    Extent::Scalar
                }
                _ => Extent::Unknown,
            },
            Expression::Unary {
                op: OpUnary::Minus | OpUnary::Plus,
                rhs,
                ..
            } => self.actual_extent(rhs),
            Expression::Binary { op, lhs, rhs, .. } => {
                binary_extent(op, self.actual_extent(lhs), self.actual_extent(rhs))
            }
            Expression::FunctionCall { name, .. } => self.call_result_extent(name),
            _ => Extent::Unknown,
        }
    }

    /// A function's declared result: a scalar, or a vector whose length this
    /// pass does not evaluate.
    fn call_result_extent(&self, name: &rumoca_core::Reference) -> Extent {
        let Some(function) = name
            .component_ref()
            .and_then(|reference| self.catalog.classes.get(reference.target_def_id()))
        else {
            return Extent::Unknown;
        };
        let outputs: Vec<_> = function
            .components
            .values()
            .filter(|component| matches!(component.causality, rumoca_core::Causality::Output(_)))
            .collect();
        match outputs.as_slice() {
            [output] if output.shape.len() == 1 || output.shape_expr.len() == 1 => {
                Extent::Vector(None)
            }
            [output] if output.shape.is_empty() && output.shape_expr.is_empty() => Extent::Scalar,
            _ => Extent::Unknown,
        }
    }

    /// The value of an Integer expression built from literals and structural
    /// Integer parameters.
    fn integer(&self, expression: &Expression) -> Option<i64> {
        match expression {
            Expression::Literal {
                value: rumoca_core::Literal::Integer(value),
                ..
            } => Some(*value),
            Expression::VarRef {
                name, subscripts, ..
            } if subscripts.is_empty() => self.scope.integer_value(name.as_str()),
            Expression::Binary { op, lhs, rhs, .. } => {
                let (lhs, rhs) = (self.integer(lhs)?, self.integer(rhs)?);
                match op {
                    OpBinary::Add => lhs.checked_add(rhs),
                    OpBinary::Sub => lhs.checked_sub(rhs),
                    OpBinary::Mul => lhs.checked_mul(rhs),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// Element `index` (1-based) of a vector actual.
    fn element_of(&self, expression: &Expression, index: usize, span: Span) -> Expression {
        match expression {
            Expression::Array {
                elements,
                kind: rumoca_core::ArrayConstructor::Array,
                ..
            } => elements[index - 1].clone(),
            Expression::BuiltinCall {
                function: BuiltinFunction::Fill,
                args,
                ..
            } => args[0].clone(),
            Expression::Unary { op, rhs, span } => Expression::Unary {
                op: op.clone(),
                rhs: Box::new(self.element_of(rhs, index, *span)),
                span: *span,
            },
            Expression::Binary { op, lhs, rhs, span } => {
                let element = |operand: &Expression| match self.actual_extent(operand) {
                    Extent::Vector(_) => self.element_of(operand, index, *span),
                    _ => operand.clone(),
                };
                Expression::Binary {
                    op: op.clone(),
                    lhs: Box::new(element(lhs)),
                    rhs: Box::new(element(rhs)),
                    span: *span,
                }
            }
            Expression::BuiltinCall {
                function,
                args,
                span,
            } if super::scalar_real_builtin(*function) => Expression::BuiltinCall {
                function: *function,
                args: args
                    .iter()
                    .map(|arg| self.element_of(arg, index, *span))
                    .collect(),
                span: *span,
            },
            Expression::VarRef {
                name, subscripts, ..
            } if subscripts.is_empty() => Expression::VarRef {
                name: name.clone(),
                subscripts: vec![Subscript::index(index as i64, span)],
                span,
            },
            other => Expression::Index {
                base: Box::new(other.clone()),
                subscripts: vec![Subscript::index(index as i64, span)],
                span,
            },
        }
    }
}

/// The extent of `lhs op rhs` for one-dimensional operands (MLS §10.6):
/// `+` and `-` take two vectors or two scalars; the element-wise operators
/// also take a scalar beside a vector; `*` scales a vector by a scalar, and
/// between two vectors it is the scalar product; `/` divides a vector by a
/// scalar. Anything else is not classified.
fn binary_extent(op: &OpBinary, lhs: Extent, rhs: Extent) -> Extent {
    use Extent::{Scalar, Unknown, Vector};
    let elementwise = matches!(
        op,
        OpBinary::AddElem | OpBinary::SubElem | OpBinary::MulElem | OpBinary::DivElem
    );
    let arithmetic = elementwise
        || matches!(
            op,
            OpBinary::Add | OpBinary::Sub | OpBinary::Mul | OpBinary::Div
        );
    match (lhs, rhs) {
        (Scalar, Scalar) if arithmetic => Scalar,
        (Vector(left), Vector(right))
            if elementwise || matches!(op, OpBinary::Add | OpBinary::Sub) =>
        {
            Vector(left.or(right))
        }
        (Vector(_), Vector(_)) if matches!(op, OpBinary::Mul) => Scalar,
        (Vector(length), Scalar) if elementwise || matches!(op, OpBinary::Mul | OpBinary::Div) => {
            Vector(length)
        }
        (Scalar, Vector(length)) if elementwise || matches!(op, OpBinary::Mul) => Vector(length),
        _ => Unknown,
    }
}
