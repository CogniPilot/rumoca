//! Eligibility for expanding a typed function call into a scalar row.

use super::*;

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    /// The inline-versus-retain decision for one call site, made once at
    /// construction. A site whose compact ABI is entirely scalar and whose
    /// body, with every callee, holds nothing only the typed owner executes
    /// lowers to scalar ops, which the scalar row programs run without the
    /// typed interpreter, whether or not a directional relation exists. A
    /// site with a tensor argument or result, or with source-ordered
    /// conditionals or checks, keeps its compact owner when that owner has a
    /// directional relation. Discrete primal calls retain their compact
    /// owner, and recursive bodies have no finite expansion.
    pub(super) fn call_site_expands_in_place(
        &self,
        function: dae::FunctionId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        registered: &crate::lower::typed_functions::RegisteredCall<'dae>,
        span: Span,
    ) -> Result<bool, LowerError> {
        if self.active_clock.is_some()
            || self.call_action_compilation
            || !(self.call_use == ScalarCallUse::PrimalAndDirectional
                || self.derivative_seeds.is_some())
            || registered.callee.recursive
        {
            return Ok(false);
        }
        // MLS 3.7 section 12.4 evaluates every actual before the call. The
        // compact owner packs each input strictly, while an in-place expansion
        // demands only the registers its outputs read, so an actual that can
        // fault keeps the compact owner.
        if !self.call_arguments_are_total(&arguments.iter().collect::<Vec<_>>()) {
            return Ok(false);
        }
        // Scalar row storage is binary64: an Integer it cannot hold keeps the
        // call typed whether or not a directional relation exists.
        if !registered.callee.scalar_storable
            || !self.integer_arguments_are_storable(function, arguments, span)?
        {
            return Ok(false);
        }
        // The generated-C scalar refresh calls a callee holding assertions or
        // loops as its ordinary function, whose observation owner carries the
        // assertions; only a seeded derivative lowering needs the body in the
        // calling row.
        if self.layout.refresh_profile == crate::RefreshProfile::Scalar
            && self.derivative_seeds.is_none()
            && crate::lower::typed_functions::holds_assertion_or_loop(self.view, function)
                .map_err(|error| LowerError::contract(error.to_string(), span))?
        {
            return Ok(false);
        }
        // Expansion into a row with different arithmetic would skip the
        // callee's checked arithmetic and its representation boundary.
        if self.layout.pure_calls.borrow().arithmetic() != self.layout.row_arithmetic {
            return Ok(false);
        }
        let expandable = crate::lower::typed_functions::is_scalar_expandable(self.view, function)
            .map_err(|error| LowerError::contract(error.to_string(), span))?;
        if registered.site.directional().is_none() {
            return Ok(expandable);
        }
        Ok(site_has_scalar_abi(&registered.site) && expandable)
    }

    /// Whether every Integer-typed argument holds only Integer values scalar
    /// row storage represents exactly. A Real input converts its argument, so
    /// that conversion rounds the value and stays expandable.
    fn integer_arguments_are_storable(
        &self,
        function: dae::FunctionId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        span: Span,
    ) -> Result<bool, LowerError> {
        let function = self.view.function(function).ok_or_else(|| {
            LowerError::contract("typed pure-call function does not resolve", span)
        })?;
        Ok(arguments
            .iter()
            .zip(function.parameter_types().iter())
            .filter(|(_, value_type)| {
                self.view
                    .value_type(*value_type)
                    .is_some_and(|value| value.scalar_type() == dae::ScalarType::Integer)
            })
            .all(|(argument, _)| {
                !crate::lower::typed_functions::expressions_hold_inexact_integer(
                    self.view,
                    [argument],
                )
            }))
    }
}

/// Whether every input and output of the call site is a scalar, so the owner
/// body has no compact tensor ABI to preserve.
fn site_has_scalar_abi(site: &solve::SolvePureCallSite) -> bool {
    site.inputs()
        .iter()
        .chain(site.outputs().iter().map(|output| output.value_type()))
        .all(|value_type| value_type.dimensions().is_empty())
}
