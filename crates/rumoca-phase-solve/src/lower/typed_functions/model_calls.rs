//! Shared registration of nested calls and their assertion ownership.

use super::{
    AssertionSlot, CallLoweringError, CalleeInterface, PureCallRegistry, RegisteredAssertion,
};
use crate::lower::call_scoped_actions::CallAssertionProjection;
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;
use std::{
    collections::{HashMap, HashSet},
    ops::Range,
};

#[derive(Clone)]
pub(super) struct RegisteredExpressionAssertion<'dae, Scope> {
    pub(super) assertion: RegisteredAssertion<'dae>,
    pub(super) projection: CallAssertionProjection,
    pub(super) scope: Scope,
    pub(super) source_result_count: usize,
    pub(super) slot_start: usize,
}

type RegisteredExpressionCalls<'dae, Scope> = (
    HashMap<dae::ExprId<'dae>, CalleeInterface<'dae>>,
    HashMap<dae::ExprId<'dae>, Range<usize>>,
    Vec<RegisteredExpressionAssertion<'dae, Scope>>,
    std::sync::Arc<[AssertionSlot]>,
    super::zero_products::SelectedCalls<'dae>,
);

impl<'dae> PureCallRegistry<'dae> {
    /// String and empty-array arguments have no numeric registers. Check
    /// their entire call trees before omitting them from an event invocation,
    /// including arguments of nested calls in the model expression.
    pub(in crate::lower) fn check_omitted_inputs(
        &mut self,
        view: dae::DaeView<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        span: rumoca_core::Span,
    ) -> Result<(), crate::LowerError> {
        let mut omitted = Vec::new();
        dae::ExpressionTraversal::new().visit_pruned(view, arguments.iter(), |id, node| {
            if super::omits_numeric_input(node.value_type()) {
                omitted.push((id, ()));
                return false;
            }
            true
        });
        if omitted.is_empty() {
            return Ok(());
        }
        let (_, _, assertions, _, _) = self
            .register_expression_calls(view, omitted, Default::default())
            .map_err(|error| error.into_lower_error(span))?;
        if let Some(first) = assertions.first() {
            return Err(crate::LowerError::unsupported(
                "an assertion in a String or empty-array argument requires an evaluation owner",
                first.assertion.provenance.span(),
            ));
        }
        Ok(())
    }

    // SPEC_0021: Exception - exhaustive expression-tree walk for nested call ownership.
    #[allow(clippy::excessive_nesting)]
    pub(super) fn register_expression_calls<Scope: Copy + Eq>(
        &mut self,
        view: dae::DaeView<'dae>,
        expressions: impl IntoIterator<Item = (dae::ExprId<'dae>, Scope)>,
        projection: super::eager_scope::ExpressionProjection,
    ) -> Result<RegisteredExpressionCalls<'dae, Scope>, CallLoweringError> {
        let expressions = expressions.into_iter().collect::<Vec<_>>();
        let mut projected = false;
        let mut roots = Vec::new();
        let mut seen = HashMap::new();
        let mut conflicts = HashSet::new();
        for &(expression, scope) in &expressions {
            projected |= projection.visit(view, [expression], |expression_id, node| {
                let dae::ExpressionOperation::Call {
                    owner,
                    function,
                    arguments,
                    ..
                } = node.operation()
                else {
                    return;
                };
                if dae::NativeTableCall::bind(view, function, arguments).is_some() {
                    // A native table interpolation (MLS §12.9) lowers to a
                    // solver table operator, not a pure call, so it is never
                    // registered in the pure-call table.
                    return;
                }
                match seen.insert(owner, scope) {
                    None => roots.push((owner, expression_id, scope)),
                    Some(previous) if previous != scope => {
                        conflicts.insert(owner);
                    }
                    Some(_) => {}
                }
            });
        }
        // A selected owner is cached by source expression alone. A projected
        // guess lowers its selections locally with its own operand demand.
        if !projected {
            super::zero_products::register_selections(
                &mut self.table,
                view,
                expressions.iter().map(|(expression, _)| *expression),
                &mut self.identities,
            )?;
        }
        for (_, expression, scope) in &roots {
            let dae::ExpressionOperation::Call { owner, .. } = view
                .expression(*expression)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .operation()
            else {
                return Err(solve::SolveProgramConstructionError::WireMismatch.into());
            };
            if conflicts.contains(&owner) || seen.get(&owner) != Some(scope) {
                return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: view
                        .expression(*expression)
                        .expect("checked call projection resolves")
                        .provenance()
                        .span(),
                }
                .into());
            }
        }
        let mut callees = HashMap::new();
        let mut predicate_ranges = HashMap::new();
        let mut slots = Vec::new();
        let mut assertions = Vec::new();
        for (owner, projection, scope) in roots {
            let registered = self.register_root(view, projection)?.callee;
            let start = slots.len();
            slots.extend(registered.assertion_slots.iter().cloned());
            let end = slots.len();
            predicate_ranges.insert(owner, start..end);
            assertions.extend(registered.assertions.iter().cloned().enumerate().map(
                |(output_offset, assertion)| RegisteredExpressionAssertion {
                    assertion: assertion.at_call(projection),
                    projection: CallAssertionProjection {
                        owner: registered.owner,
                        output_offset,
                    },
                    scope,
                    source_result_count: registered.result_leaf_count,
                    slot_start: start,
                },
            ));
            callees.insert(owner, registered);
        }
        let selected_calls = if projected {
            Default::default()
        } else {
            std::sync::Arc::new(self.identities.selected_calls.clone())
        };
        Ok((
            callees,
            predicate_ranges,
            assertions,
            slots.into(),
            selected_calls,
        ))
    }
}
