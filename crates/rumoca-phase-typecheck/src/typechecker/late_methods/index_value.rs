//! Typed source facts for index and scalar domain checks (MLS §§3.3, 10.3, 10.5).
use super::*;
use crate::semantic_scope::{ConstantArray, Element, ungroup};
use rumoca_eval_ast::ast_scalar::{self, AstScalarContext};
use rumoca_eval_ast::eval::{self, VariabilityLevel};
use rumoca_ir_ast::ComponentReference;

impl TypeChecker {
    pub(in crate::typechecker) fn index_value(
        &self,
        expr: &Expression,
        extent: usize,
        types: &TypeTable,
    ) -> Option<i64> {
        let context = SourceOperand::new(self, types);
        context.position(expr, extent, context.scope(), 0)
    }

    fn plain_constant(&self, expr: &Expression) -> bool {
        let Expression::ComponentReference(reference) = expr else {
            return false;
        };
        reference.parts.iter().all(|part| part.subs.is_none())
            && !self.is_iterator_reference(reference)
            && matches!(
                self.lookup_component_reference_variability(reference),
                SemanticLookup::Found(VariabilityLevel::Constant)
            )
    }
}

#[derive(Clone, Copy)]
pub(super) struct SourceOperand<'a> {
    checker: &'a TypeChecker,
    types: &'a TypeTable,
    extent: Option<usize>,
}

impl<'a> SourceOperand<'a> {
    pub(super) fn new(checker: &'a TypeChecker, types: &'a TypeTable) -> Self {
        Self {
            checker,
            types,
            extent: None,
        }
    }

    pub(super) fn scope(&self) -> &str {
        self.checker
            .current_instance_scope
            .as_ref()
            .map_or("", ComponentPath::as_str)
    }

    fn has_type(&self, expr: &Expression, expected: TypeId) -> bool {
        self.checker
            .infer_expression_type(expr, self.types)
            .is_some_and(|ty| self.checker.resolve_type_root(self.types, ty) == expected)
    }

    fn position(&self, expr: &Expression, extent: usize, scope: &str, depth: usize) -> Option<i64> {
        let inner = Self {
            extent: Some(extent),
            ..*self
        };
        ast_scalar::eval_integer(expr, &inner, scope, depth)
    }

    /// Each coordinate binds end to the corresponding axis. An unresolved
    /// selector or a non-Integer domain cannot establish a scalar position.
    fn array_read(&self, expr: &Expression, scope: &str, depth: usize) -> Option<Element> {
        let select = |index: &Expression, extent| self.position(index, extent, scope, depth);
        let (reference, subscripts, domains) = match expr {
            Expression::ComponentReference(cr) => {
                let (last, prefix) = cr.parts.split_last()?;
                let subs = last.subs.as_deref()?;
                if prefix.iter().any(|part| part.subs.is_some()) {
                    return None;
                }
                (
                    cr,
                    subs,
                    self.checker.component_subscript_domains(cr, self.types),
                )
            }
            Expression::ArrayIndex {
                base, subscripts, ..
            } => {
                let root = ungroup(base);
                if matches!(root, Expression::Array { .. }) {
                    return ConstantArray::from_constructor(root, self, scope)?
                        .project(subscripts, select);
                }
                let Expression::ComponentReference(cr) = root else {
                    return None;
                };
                if cr.parts.iter().any(|part| part.subs.is_some()) {
                    return None;
                }
                (
                    cr,
                    subscripts.as_slice(),
                    self.checker.expression_index_domains(root, self.types),
                )
            }
            _ => return None,
        };
        if domains.len() != subscripts.len()
            || domains.iter().any(|&ty| ty != self.types.integer())
            || self.checker.is_iterator_reference(reference)
        {
            return None;
        }
        let values = self.checker.current_instance_semantics.constant_array(
            reference,
            self.checker.current_class_instance_id,
            self.checker.current_instance_scope.as_ref(),
        )?;
        values.project(subscripts, select)
    }

    /// Exact shape evidence differs from shape compatibility. Only a selected
    /// operand or agreement of all still possible outcomes proves an extent.
    pub(super) fn shape(&self, expr: &Expression) -> Option<Vec<usize>> {
        match expr {
            Expression::Parenthesized { inner, .. } => self.shape(inner),
            Expression::Terminal { .. } | Expression::ComponentReference(_) => {
                self.checker.infer_expression_shape(expr, self.types)
            }
            Expression::Array { elements, kind, .. } => {
                let shapes = elements
                    .iter()
                    .map(|e| self.shape(e))
                    .collect::<Option<Vec<_>>>()?;
                kind.checked_dimensions(&shapes)
            }
            Expression::If {
                branches,
                else_branch,
                ..
            } => self.conditional_shape(branches, else_branch),
            _ => None,
        }
    }
    fn conditional_shape(
        &self,
        branches: &[(Expression, Expression)],
        else_branch: &Expression,
    ) -> Option<Vec<usize>> {
        let mut possible = None;
        for (condition, value) in branches {
            let selected = ast_scalar::eval_boolean(condition, self, self.scope(), 0);
            if selected == Some(false) {
                continue;
            }
            let shape = self.shape(value)?;
            if possible.as_ref().is_some_and(|prior| prior != &shape) {
                return None;
            }
            if selected == Some(true) {
                return Some(shape);
            }
            possible = Some(shape);
        }
        let fallback = self.shape(else_branch)?;
        possible
            .is_none_or(|other| other == fallback)
            .then_some(fallback)
    }
}

impl AstScalarContext for SourceOperand<'_> {
    fn integer_axis_end(&self) -> Option<i64> {
        i64::try_from(self.extent?).ok()
    }

    fn lookup_integer(&self, expr: &Expression, scope: &str, depth: usize) -> Option<i64> {
        if self.checker.plain_constant(expr) {
            return self
                .has_type(expr, self.types.integer())
                .then(|| eval::eval_integer_with_scope(expr, &self.checker.eval_ctx, scope))
                .flatten();
        }
        let Element::Integer(value) = self.array_read(expr, scope, depth)? else {
            return None;
        };
        if !self.has_type(expr, self.types.integer()) {
            return None;
        }
        Some(value)
    }

    fn lookup_boolean(&self, expr: &Expression, scope: &str, depth: usize) -> Option<bool> {
        if self.checker.plain_constant(expr) {
            return self
                .has_type(expr, self.types.boolean())
                .then(|| eval::eval_boolean_with_scope(expr, &self.checker.eval_ctx, scope))
                .flatten();
        }
        let Element::Boolean(value) = self.array_read(expr, scope, depth)? else {
            return None;
        };
        if !self.has_type(expr, self.types.boolean()) {
            return None;
        }
        Some(value)
    }

    fn lookup_real(&self, expr: &Expression, scope: &str, depth: usize) -> Option<f64> {
        if self.checker.plain_constant(expr) {
            return eval::eval_real_with_scope(expr, &self.checker.eval_ctx, scope);
        }
        let value = self.lookup_integer(expr, scope, depth)?;
        rumoca_core::integer_within_binary64_exact_range(value).then_some(value as f64)
    }

    fn integer_binary(
        &self,
        op: &rumoca_core::OpBinary,
        lhs: i64,
        rhs: i64,
        _: Span,
    ) -> Option<i64> {
        ast_scalar::index_binary_operator(op)?(lhs, rhs)
    }

    fn call_integer(
        &self,
        comp: &ComponentReference,
        args: &[Expression],
        scope: &str,
        depth: usize,
        _: Span,
    ) -> Option<i64> {
        let [array, dimension] = args else {
            return None;
        };
        let function = self
            .checker
            .predefined_intrinsics
            .resolve(comp.target_def_id())?;
        if function != rumoca_core::BuiltinFunction::Size {
            return None;
        }
        let axis = usize::try_from(ast_scalar::eval_integer(dimension, self, scope, depth)?)
            .ok()?
            .checked_sub(1)?;
        i64::try_from(*self.shape(array)?.get(axis)?).ok()
    }

    fn call_real(
        &self,
        comp: &ComponentReference,
        args: &[Expression],
        scope: &str,
        depth: usize,
        span: Span,
    ) -> Option<f64> {
        if args.len() == 2 {
            let value = self.call_integer(comp, args, scope, depth, span)?;
            return rumoca_core::integer_within_binary64_exact_range(value).then_some(value as f64);
        }
        let [arg] = args else { return None };
        let function = self
            .checker
            .predefined_intrinsics
            .resolve(comp.target_def_id())?;
        let operand = ast_scalar::eval_real(arg, self, scope, depth)?;
        rumoca_eval_ast::real_domain::fold_unary(function, operand)
    }
}
