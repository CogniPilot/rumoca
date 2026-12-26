//! Preserve a bounded moving window as an offset domain during DAE lowering.

use super::*;
use crate::construction::function_shapes::exact_range_distance;
use rumoca_core::{DefId, ForIndex, IndexBinderProvenance, Statement};

pub(super) struct Window {
    pub axis: rumoca_core::ForIndex,
    pub select: Expression,
    coordinate: Expression,
    original: DefId,
    geometry: Geometry,
}

#[derive(Clone)]
struct Geometry {
    base: Expression,
    lower: Expression,
    upper: Expression,
    coordinate_bounds: (i64, i64),
    last_offset: i64,
}

impl Window {
    pub(super) fn of(
        index: &ForIndex,
        envelope: &DependentEnvelope,
        shapes: &ShapeEnvironment,
        span: Span,
    ) -> Option<Self> {
        let Expression::Range { start, end, .. } = &index.range else {
            return None;
        };
        let (lower, upper) = match envelope.step {
            1 => (start.as_ref(), end.as_ref()),
            -1 => (end.as_ref(), start.as_ref()),
            _ => return None,
        };
        let last = maximum_offset(lower, upper, shapes)?;
        Self::from_bounds(index.binder, (lower, upper), envelope, shapes, span, last)
    }

    fn from_bounds(
        binder: IndexBinderProvenance,
        (lower, upper): (&Expression, &Expression),
        envelope: &DependentEnvelope,
        shapes: &ShapeEnvironment,
        span: Span,
        last: i64,
    ) -> Option<Self> {
        let (min_start, max_start) = total_bounds(lower, shapes)?;
        let (_, max_end) = total_bounds(upper, shapes)?;
        if min_start < envelope.lower
            || max_end > envelope.upper
            || last < 0
            || last >= max_end.checked_sub(min_start)?
        {
            return None;
        }

        // Keep even the unselected coordinates inside the original domain.
        // A clipped window can move left and skip its leading coordinates
        // while visiting the same active points in the same order.
        let latest_base = max_end.checked_sub(last)?;
        let shifted = max_start > latest_base;
        let base = if shifted {
            Expression::BuiltinCall {
                function: BuiltinFunction::Min,
                args: vec![
                    lower.clone(),
                    Expression::Literal {
                        value: Literal::Integer(latest_base),
                        span,
                    },
                ],
                span,
            }
        } else {
            lower.clone()
        };
        let geometry = Geometry {
            base,
            lower: lower.clone(),
            upper: upper.clone(),
            coordinate_bounds: (min_start, max_end),
            last_offset: last,
        };
        Self::issue(binder, geometry, envelope.step, span, |coordinate| {
            let high = binary(OpBinary::Le, coordinate.clone(), upper.clone(), span);
            if shifted {
                let low = binary(OpBinary::Ge, coordinate.clone(), lower.clone(), span);
                binary(OpBinary::And, low, high, span)
            } else {
                high
            }
        })
    }

    fn issue(
        binder: IndexBinderProvenance,
        geometry: Geometry,
        step: i64,
        span: Span,
        select: impl FnOnce(&Expression) -> Expression,
    ) -> Option<Self> {
        let IndexBinderProvenance::Source(original) = binder else {
            return None;
        };
        let name = format!("__rumoca_range_offset_{}", span.start.0);
        let offset = Expression::VarRef {
            name: Reference::generated(&name),
            subscripts: Vec::new(),
            span,
        };
        let coordinate = binary(OpBinary::Add, geometry.base.clone(), offset, span);
        Some(Self {
            axis: rumoca_core::ForIndex {
                binder: IndexBinderProvenance::Generated,
                ident: name,
                range: oriented_integer_range(0, geometry.last_offset, step, span),
            },
            select: select(&coordinate),
            coordinate,
            original,
            geometry,
        })
    }

    fn restrict(
        &self,
        index: &ForIndex,
        envelope: &DependentEnvelope,
        bounds: Mask<'_>,
        span: Span,
    ) -> Option<Self> {
        let (minimum, maximum) = self.geometry.coordinate_bounds;
        if minimum < envelope.lower
            || maximum > envelope.upper
            || self.geometry.last_offset >= envelope.upper.checked_sub(envelope.lower)?
            || !self.is_endpoint_or_binder(bounds.lower.1, &self.geometry.lower)
            || !self.is_endpoint_or_binder(bounds.upper.1, &self.geometry.upper)
            || super::super::loop_local_substitution::expression_reads_name(
                &self.geometry.base,
                &VarName::new(&index.ident),
            )
        {
            return None;
        }
        Self::issue(
            index.binder,
            self.geometry.clone(),
            envelope.step,
            span,
            |coordinate| bounds.select(coordinate, span),
        )
    }

    fn is_endpoint_or_binder(&self, bound: &Expression, endpoint: &Expression) -> bool {
        is_binder(bound, self.original) || same_endpoint(bound, endpoint)
    }

    pub(super) fn rewrite(
        &mut self,
        equations: &[rumoca_core::Statement],
    ) -> Vec<rumoca_core::Statement> {
        self.rewrite_statements(equations)
    }
}

fn same_endpoint(lhs: &Expression, rhs: &Expression) -> bool {
    match (lhs, rhs) {
        (
            Expression::VarRef {
                name: lhs,
                subscripts: left,
                ..
            },
            Expression::VarRef {
                name: rhs,
                subscripts: right,
                ..
            },
        ) => {
            left.is_empty()
                && right.is_empty()
                && lhs.target_def_id().is_some()
                && lhs.target_def_id() == rhs.target_def_id()
                && lhs.var_name() == rhs.var_name()
        }
        (Expression::Literal { value: lhs, .. }, Expression::Literal { value: rhs, .. }) => {
            lhs == rhs
        }
        _ => false,
    }
}

#[derive(Clone, Copy)]
struct Mask<'a> {
    lower: (&'a OpBinary, &'a Expression),
    upper: (&'a OpBinary, &'a Expression),
}

impl Mask<'_> {
    fn select(self, coordinate: &Expression, span: Span) -> Expression {
        let low = binary(
            self.lower.0.clone(),
            coordinate.clone(),
            self.lower.1.clone(),
            span,
        );
        let high = binary(
            self.upper.0.clone(),
            coordinate.clone(),
            self.upper.1.clone(),
            span,
        );
        binary(OpBinary::And, low, high, span)
    }
}

fn total_bounds(expression: &Expression, shapes: &ShapeEnvironment) -> Option<(i64, i64)> {
    match expression {
        Expression::Literal {
            value: Literal::Integer(_),
            ..
        } => {}
        Expression::VarRef {
            name, subscripts, ..
        } if subscripts.is_empty()
            && name.component_ref().is_none_or(|reference| {
                reference.parts().iter().all(|part| part.subs.is_empty())
            }) => {}
        Expression::Binary {
            op: OpBinary::Add | OpBinary::Sub | OpBinary::Mul,
            lhs,
            rhs,
            ..
        } => {
            total_bounds(lhs, shapes)?;
            total_bounds(rhs, shapes)?;
        }
        Expression::BuiltinCall {
            function: BuiltinFunction::Min,
            args,
            ..
        } => {
            let [left, right] = args.as_slice() else {
                return None;
            };
            total_bounds(left, shapes)?;
            total_bounds(right, shapes)?;
        }
        _ => return None,
    }
    let (lower, upper) = shapes.proven_integer_interval(expression).bounds()?;
    i32::try_from(lower).ok()?;
    i32::try_from(upper).ok()?;
    Some((lower, upper))
}

pub(super) fn masked<'a>(
    index: &ForIndex,
    statements: &'a [Statement],
    previous: &[Statement],
    envelope: &DependentEnvelope,
    (shapes, enclosing): (&ShapeEnvironment, Option<&Window>),
    span: Span,
) -> Option<(Window, &'a [Statement])> {
    let [
        Statement::If {
            cond_blocks,
            else_block: None,
            ..
        },
    ] = statements
    else {
        return None;
    };
    let [branch] = cond_blocks.as_slice() else {
        return None;
    };
    let Expression::Binary {
        op: OpBinary::And,
        lhs,
        rhs,
        ..
    } = &branch.cond
    else {
        return None;
    };
    let lower = selector_bound(index, lhs)?;
    let upper = selector_bound(index, rhs)?;
    if !matches!(lower.0, OpBinary::Ge | OpBinary::Gt)
        || !matches!(upper.0, OpBinary::Le | OpBinary::Lt)
    {
        return None;
    }
    let (start, end) = (lower.1, upper.1);
    let binder = VarName::new(&index.ident);
    if [start, end]
        .iter()
        .any(|bound| super::super::loop_local_substitution::expression_reads_name(bound, &binder))
    {
        return None;
    }
    let range = Expression::Range {
        start: Box::new(start.clone()),
        end: Box::new(end.clone()),
        step: None,
        span,
    };
    require_entry_invariant_range(&range, &branch.stmts, span).ok()?;
    if let Some(enclosing) = enclosing
        && let Some(window) = enclosing.restrict(index, envelope, Mask { lower, upper }, span)
    {
        return Some((window, &branch.stmts));
    }
    if *lower.0 != OpBinary::Ge || *upper.0 != OpBinary::Le {
        return None;
    }
    let last = maximum_offset(start, end, shapes).or_else(|| {
        let definition = preceding_definition(end, previous)?;
        maximum_offset(start, definition, shapes)
    })?;
    let window = Window::from_bounds(index.binder, (start, end), envelope, shapes, span, last)?;
    Some((window, &branch.stmts))
}

fn selector_bound<'a>(
    index: &ForIndex,
    expression: &'a Expression,
) -> Option<(&'a OpBinary, &'a Expression)> {
    let IndexBinderProvenance::Source(id) = index.binder else {
        return None;
    };
    let Expression::Binary { op, lhs, rhs, .. } = expression else {
        return None;
    };
    is_binder(lhs, id).then_some((op, rhs.as_ref()))
}

fn is_binder(expression: &Expression, id: DefId) -> bool {
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return false;
    };
    subscripts.is_empty() && name.target_def_id() == Some(id)
}

fn preceding_definition<'a>(end: &Expression, previous: &'a [Statement]) -> Option<&'a Expression> {
    let Expression::VarRef {
        name, subscripts, ..
    } = end
    else {
        return None;
    };
    if !subscripts.is_empty() {
        return None;
    }
    let bound = name.target_def_id()?;
    let mut overwritten = vec![name.var_name().clone()];
    for statement in previous.iter().rev() {
        let Statement::Assignment { comp, value, .. } = statement else {
            return None;
        };
        let [part] = comp.parts() else { return None };
        if !part.subs.is_empty() {
            return None;
        }
        if bound == part.def_id {
            let untouched = overwritten.iter().all(|target| {
                !super::super::loop_local_substitution::expression_reads_name(value, target)
            });
            return untouched.then_some(value);
        }
        if !matches!(value, Expression::Literal { .. }) {
            return None;
        }
        overwritten.push(VarName::new(&part.ident));
    }
    None
}

fn maximum_offset(start: &Expression, end: &Expression, shapes: &ShapeEnvironment) -> Option<i64> {
    match end {
        Expression::BuiltinCall {
            function: BuiltinFunction::Min,
            args,
            ..
        } if args.len() == 2 => args
            .iter()
            .filter_map(|arg| exact_range_distance(start, arg, shapes))
            .min(),
        _ => exact_range_distance(start, end, shapes),
    }
}

fn binary(op: OpBinary, lhs: Expression, rhs: Expression, span: Span) -> Expression {
    Expression::Binary {
        op,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
        span,
    }
}

impl ExpressionRewriter for Window {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_var_ref_expression(
        &mut self,
        name: &Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Expression {
        if subscripts.is_empty() && name.target_def_id() == Some(self.original) {
            return self.coordinate.clone();
        }
        Expression::VarRef {
            name: self.rewrite_reference(name),
            subscripts: self.rewrite_subscripts(subscripts),
            span,
        }
    }
}

impl StatementRewriter for Window {}
