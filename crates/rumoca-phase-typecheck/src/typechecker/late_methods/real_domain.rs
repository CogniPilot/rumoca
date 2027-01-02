//! Active scalar calls with statically proven real argument domains.
use super::*;
use rumoca_eval_ast::ast_scalar::{self, AstScalarContext};
use rumoca_eval_ast::eval::VariabilityLevel;
use rumoca_eval_ast::real_domain::RealDomain;
use rumoca_ir_ast::ComponentReference;

impl TypeChecker {
    pub(in crate::typechecker) fn check_real_domain(
        &mut self,
        comp: &ComponentReference,
        name: &str,
        argument: &Expression,
    ) {
        let Some(function) = rumoca_core::BuiltinFunction::from_name(name) else {
            return;
        };
        let Some(domain) = RealDomain::of(function) else {
            return;
        };
        if self
            .predefined_intrinsics
            .shadowed(function, name, comp.target_def_id())
        {
            return;
        }
        let scope = self
            .current_instance_scope
            .as_ref()
            .map_or("", ComponentPath::as_str);
        let operand = ast_scalar::eval_real(argument, &ConstantOperand(self), scope, 0);
        let Err(invalid) = domain.check(operand) else {
            return;
        };
        let Some(span) =
            self.diagnostic_location_span(&comp.parts[0].ident.location, "builtin domain")
        else {
            return;
        };
        self.emit_typecheck_error(TypeCheckError::phase_diagnostic(
            "ET012",
            format!(
                "invalid {name}({invalid}): argument must satisfy {} (MLS §3.7)",
                domain.requirement()
            ),
            "invalid builtin argument domain",
            span,
        ));
    }
}

/// Share arithmetic and branch selection with the scalar evaluator, without
/// treating a parameter default or a shadowed iterator as a closed value.
struct ConstantOperand<'a>(&'a TypeChecker);

impl AstScalarContext for ConstantOperand<'_> {
    fn lookup_real(&self, expr: &Expression, scope: &str, _: usize) -> Option<f64> {
        let Expression::ComponentReference(reference) = expr else {
            return None;
        };
        if self.0.is_iterator_reference(reference)
            || reference.parts.iter().any(|part| part.subs.is_some())
            || !matches!(
                self.0.lookup_component_reference_variability(reference),
                SemanticLookup::Found(VariabilityLevel::Constant)
            )
        {
            return None;
        }
        rumoca_eval_ast::eval::eval_real_with_scope(expr, &self.0.eval_ctx, scope)
    }

    fn lookup_integer(&self, _: &Expression, _: &str, _: usize) -> Option<i64> {
        None
    }
    fn lookup_boolean(&self, _: &Expression, _: &str, _: usize) -> Option<bool> {
        None
    }
    fn integer_binary(
        &self,
        op: &rumoca_core::OpBinary,
        lhs: i64,
        rhs: i64,
        _: Span,
    ) -> Option<i64> {
        rumoca_core::eval_ast_integer_binary(op, lhs, rhs)
    }

    fn call_real(
        &self,
        comp: &ComponentReference,
        args: &[Expression],
        scope: &str,
        depth: usize,
        _: Span,
    ) -> Option<f64> {
        let [arg] = args else { return None };
        let function = self.0.predefined_intrinsics.resolve(comp.target_def_id())?;
        let operand = ast_scalar::eval_real(arg, self, scope, depth)?;
        rumoca_eval_ast::real_domain::fold_unary(function, operand)
    }

    fn call_integer(
        &self,
        _: &ComponentReference,
        _: &[Expression],
        _: &str,
        _: usize,
        _: Span,
    ) -> Option<i64> {
        None
    }
}
