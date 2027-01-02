//! Proof of an Integer coordinate in the current instance (MLS §§10.3, 10.5).
use super::*;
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
        let scope = self
            .current_instance_scope
            .as_ref()
            .map_or("", ComponentPath::as_str);
        ast_scalar::eval_integer(
            expr,
            &IndexOperand {
                checker: self,
                extent,
                types,
            },
            scope,
            0,
        )
    }

    // Do not follow a parameter default, shadow an iterator, or carry the
    // enclosing end through another reference's subscripts.
    pub(super) fn is_plain_constant(&self, expr: &Expression) -> bool {
        let Expression::ComponentReference(reference) = expr else {
            return false;
        };
        !self.is_iterator_reference(reference)
            && reference.parts.iter().all(|part| part.subs.is_none())
            && matches!(
                self.lookup_component_reference_variability(reference),
                SemanticLookup::Found(VariabilityLevel::Constant)
            )
    }
}

struct IndexOperand<'a> {
    checker: &'a TypeChecker,
    extent: usize,
    types: &'a TypeTable,
}

impl IndexOperand<'_> {
    fn constant_of_type(&self, expr: &Expression, expected: TypeId) -> bool {
        self.checker.is_plain_constant(expr)
            && self
                .checker
                .infer_expression_type(expr, self.types)
                .is_some_and(|ty| self.checker.resolve_type_root(self.types, ty) == expected)
    }
}

impl AstScalarContext for IndexOperand<'_> {
    fn integer_axis_end(&self) -> Option<i64> {
        i64::try_from(self.extent).ok()
    }

    fn lookup_integer(&self, expr: &Expression, scope: &str, _: usize) -> Option<i64> {
        if !self.constant_of_type(expr, self.types.integer()) {
            return None;
        }
        eval::eval_integer_with_scope(expr, &self.checker.eval_ctx, scope)
    }

    fn lookup_boolean(&self, expr: &Expression, scope: &str, _: usize) -> Option<bool> {
        if !self.constant_of_type(expr, self.types.boolean()) {
            return None;
        }
        eval::eval_boolean_with_scope(expr, &self.checker.eval_ctx, scope)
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
        // Require a concrete path shape. A speculative merged expression
        // shape cannot prove an extent of a selected conditional operand.
        rumoca_ir_ast::expression_component_path(array)?;
        let shape = self.checker.infer_expression_shape(array, self.types)?;
        i64::try_from(*shape.get(axis)?).ok()
    }
}
