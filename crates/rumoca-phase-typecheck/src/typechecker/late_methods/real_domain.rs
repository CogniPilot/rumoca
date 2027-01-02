//! Active scalar calls with statically proven real argument domains.
use super::index_value::SourceOperand;
use super::*;
use rumoca_eval_ast::ast_scalar;
use rumoca_eval_ast::real_domain::RealDomain;
use rumoca_ir_ast::ComponentReference;

impl TypeChecker {
    pub(in crate::typechecker) fn check_real_domain(
        &mut self,
        comp: &ComponentReference,
        name: &str,
        argument: &Expression,
        types: &TypeTable,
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
        let operand = ast_scalar::eval_real(argument, &SourceOperand::new(self, types), scope, 0);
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
