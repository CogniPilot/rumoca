//! A pure projection of the Modelica statements supplying an event matrix.
//! The foreign writer, its lifecycle and its Boolean result never enter the
//! pure call table. The event owner consumes the returned Real array.

use super::*;

impl<'dae> PureCallRegistry<'dae> {
    pub(in crate::lower) fn register_matrix(
        &mut self,
        view: dae::DaeView<'dae>,
        function: dae::FunctionView<'dae>,
        statements: &[dae::FunctionStatementView<'dae>],
        matrix: dae::ExprId<'dae>,
        span: rumoca_core::Span,
    ) -> Result<solve::SolvePureCallSite, CallLoweringError> {
        let arithmetic = self.arithmetic();
        let interface = FunctionInterface::lower(view, function, arithmetic)?;
        let carried = carried_states::CarriedStates::lower(view, function, &interface, arithmetic)?;
        let mut roots = assertions::statement_roots(statements.iter().cloned(), &|_, _| false);
        roots.push(matrix);
        let inventory = assertions::FunctionAssertionInventory::for_region(
            view,
            statements.iter().cloned(),
            roots.clone(),
        )?;
        let invalid =
            || solve::SolveProgramConstructionError::InvalidCallInterface { provenance: span };
        let unsupported = || CallLoweringError::unsupported_procedure(view, function.id(), span);
        if !inventory.assertions.is_empty()
            || !carried.is_empty()
            || !interface.runtime_inputs.is_empty()
        {
            return Err(unsupported());
        }
        let mut callees = HashMap::new();
        for nested in assertions::call_owners(view, roots) {
            let registered = self.register_root(view, nested)?;
            if !registered.callee.assertions.is_empty() {
                return Err(unsupported());
            }
            callees.insert(nested, registered.callee);
        }
        let body = OwnerBody {
            function,
            interface: &interface,
            inventory: &inventory,
            layout: AssertionLayout::default(),
            callees: callees.into(),
            carried: carried.into(),
            selected_calls: Default::default(),
        };
        let matrix_type = view.expression(matrix).ok_or_else(invalid)?.value_type_id();
        let outputs = lower_value_type_leaves(view, matrix_type, arithmetic)?
            .into_iter()
            .map(solve::SolvePureCallOutput::result)
            .collect();
        let identity = self.identities.issue(span)?;
        let owner = self.table.add_owner(
            identity,
            interface.inputs.clone(),
            outputs,
            solve::SolvePureCallProvenance::declared(span, function.declaration().span()),
            |builder, inputs, results| {
                let mut lowerer = body.enter(view, builder, (inputs, &[]), span)?;
                lowerer.statements(statements.iter().cloned())?;
                let value = lowerer.expression(matrix)?;
                let ([output], [value]) = (results, value.leaves.as_slice()) else {
                    return Err(invalid());
                };
                lowerer.builder.store(*output, *value, span)
            },
        )?;
        Ok(self.table.call_site(owner).ok_or_else(invalid)?)
    }
}
