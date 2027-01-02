use crate::{ComponentReference, Expression, ForIndex, Subscript};
use std::sync::Arc;

/// Trait for transforming expressions.
///
/// Override specific `transform_*` methods to customize behavior.
/// Default implementations recursively transform children.
pub trait ExpressionTransformer {
    /// Transform any expression.
    fn transform_expression(&mut self, expr: Expression) -> Expression {
        self.walk_expression(expr)
    }

    /// Transform an `Arc`-held child without deep-copying the subtree.
    ///
    /// When the `Arc` is uniquely owned (the overwhelmingly common case for a
    /// rewrite pass that owns its tree) the existing allocation is reused and
    /// the child is transformed in place. When the node is shared, the trait
    /// falls back to copy-on-write so the other holder keeps the old subtree.
    fn transform_arc(&mut self, mut arc: Arc<Expression>) -> Arc<Expression> {
        let Some(slot) = Arc::get_mut(&mut arc) else {
            return Arc::new(self.transform_expression((*arc).clone()));
        };
        // The placeholder only has to survive until the line below overwrites
        // it; it reuses the child's own span so no dummy provenance is minted.
        let placeholder = Expression::Empty { span: slot.span() };
        let taken = std::mem::replace(slot, placeholder);
        *slot = self.transform_expression(taken);
        arc
    }

    /// Recursively transform an expression using the default traversal.
    fn walk_expression(&mut self, expr: Expression) -> Expression {
        use Expression::*;
        let span = expr.span();
        match expr {
            Empty { .. } | Terminal { .. } => expr,
            Range {
                start, step, end, ..
            } => Range {
                start: self.transform_arc(start),
                step: step.map(|s| self.transform_arc(s)),
                end: self.transform_arc(end),
                span,
            },
            Unary { op, rhs, .. } => Unary {
                op,
                rhs: self.transform_arc(rhs),
                span,
            },
            Binary { op, lhs, rhs, .. } => Binary {
                op,
                lhs: self.transform_arc(lhs),
                rhs: self.transform_arc(rhs),
                span,
            },
            ComponentReference(cr) => self.transform_component_reference(cr),
            FunctionCall {
                comp,
                args,
                is_partial_application,
                ..
            } => self.transform_function_call(comp, args, is_partial_application, span),
            ClassModification {
                target,
                modifications,
                each_flags,
                final_flags,
                redeclare_flags,
                binding,
                ..
            } => ClassModification {
                target: self.transform_component_ref_inner(target),
                modifications: transform_elements(self, modifications),
                each_flags,
                final_flags,
                redeclare_flags,
                binding: binding.map(|value| self.transform_arc(value)),
                span,
            },
            NamedArgument { name, value, .. } => NamedArgument {
                name,
                value: self.transform_arc(value),
                span,
            },
            Modification { target, value, .. } => Modification {
                target: self.transform_component_ref_inner(target),
                value: self.transform_arc(value),
                span,
            },
            Array { elements, kind, .. } => Array {
                elements: transform_elements(self, elements),
                kind,
                span,
            },
            Tuple { elements, .. } => Tuple {
                elements: transform_elements(self, elements),
                span,
            },
            If {
                branches,
                else_branch,
                ..
            } => transform_branches(self, branches, else_branch, span),
            Parenthesized { inner, .. } => Parenthesized {
                inner: self.transform_arc(inner),
                span,
            },
            ArrayComprehension {
                expr,
                indices,
                filter,
                ..
            } => transform_comprehension(self, expr, indices, filter, span),
            ArrayIndex {
                base, subscripts, ..
            } => ArrayIndex {
                base: self.transform_arc(base),
                subscripts: transform_subscripts(self, subscripts),
                span,
            },
            FieldAccess {
                base,
                field,
                field_def_id,
                ..
            } => FieldAccess {
                base: self.transform_arc(base),
                field,
                field_def_id,
                span,
            },
        }
    }

    /// Transform a component reference expression.
    fn transform_component_reference(&mut self, cr: ComponentReference) -> Expression {
        Expression::ComponentReference(self.transform_component_ref_inner(cr))
    }

    /// Transform a ComponentReference struct (internal helper).
    fn transform_component_ref_inner(&mut self, mut cr: ComponentReference) -> ComponentReference {
        for part in &mut cr.parts {
            if let Some(subscripts) = &mut part.subs {
                *subscripts = transform_subscripts(self, std::mem::take(subscripts));
            }
        }
        cr
    }

    /// Transform a function call.
    fn transform_function_call(
        &mut self,
        comp: ComponentReference,
        args: Vec<Expression>,
        is_partial_application: bool,
        span: rumoca_core::Span,
    ) -> Expression {
        Expression::FunctionCall {
            comp: self.transform_component_ref_inner(comp),
            args: transform_elements(self, args),
            is_partial_application,
            span,
        }
    }

    /// Transform a for-loop index.
    fn transform_for_index(&mut self, idx: ForIndex) -> ForIndex {
        ForIndex {
            binder: idx.binder,
            ident: idx.ident,
            range: self.transform_expression(idx.range),
        }
    }

    /// Transform a subscript.
    fn transform_subscript(&mut self, sub: Subscript) -> Subscript {
        match sub {
            Subscript::Expression(expr) => Subscript::Expression(self.transform_expression(expr)),
            other => other,
        }
    }
}

fn transform_elements<T: ExpressionTransformer + ?Sized>(
    visitor: &mut T,
    elements: Vec<Expression>,
) -> Vec<Expression> {
    elements
        .into_iter()
        .map(|expr| visitor.transform_expression(expr))
        .collect()
}

fn transform_subscripts<T: ExpressionTransformer + ?Sized>(
    visitor: &mut T,
    subscripts: Vec<Subscript>,
) -> Vec<Subscript> {
    subscripts
        .into_iter()
        .map(|sub| visitor.transform_subscript(sub))
        .collect()
}

fn transform_branches<T: ExpressionTransformer + ?Sized>(
    visitor: &mut T,
    branches: Vec<(Expression, Expression)>,
    else_branch: Arc<Expression>,
    span: rumoca_core::Span,
) -> Expression {
    Expression::If {
        branches: branches
            .into_iter()
            .map(|(condition, value)| {
                (
                    visitor.transform_expression(condition),
                    visitor.transform_expression(value),
                )
            })
            .collect(),
        else_branch: visitor.transform_arc(else_branch),
        span,
    }
}

fn transform_comprehension<T: ExpressionTransformer + ?Sized>(
    visitor: &mut T,
    expr: Arc<Expression>,
    indices: Vec<ForIndex>,
    filter: Option<Arc<Expression>>,
    span: rumoca_core::Span,
) -> Expression {
    // Stateful visitors observe source order: body, index ranges, then filter.
    Expression::ArrayComprehension {
        expr: visitor.transform_arc(expr),
        indices: indices
            .into_iter()
            .map(|index| visitor.transform_for_index(index))
            .collect(),
        filter: filter.map(|value| visitor.transform_arc(value)),
        span,
    }
}
