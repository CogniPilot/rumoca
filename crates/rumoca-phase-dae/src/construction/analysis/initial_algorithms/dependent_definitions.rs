//! MLS §8.6. An explicit discrete initialization may depend on another
//! explicit initialization. Schedule only the acyclic part whose operands
//! already have values. Every other row keeps its ordinary residual owner.

use super::*;

struct Candidate<'flat> {
    target: &'flat VarName,
    row: usize,
    value: &'flat Expression,
    span: Span,
}

#[derive(Default)]
pub(super) struct DependentDefinitions<'flat> {
    pending: Vec<Candidate<'flat>>,
}

impl<'flat> DependentDefinitions<'flat> {
    pub(super) fn record(
        &mut self,
        target: &'flat VarName,
        row: usize,
        value: &'flat Expression,
        span: Span,
    ) {
        self.pending.push(Candidate {
            target,
            row,
            value,
            span,
        });
    }

    pub(super) fn claim_ready(
        &mut self,
        flat: &flat::Model,
        roles: &HashMap<VarName, PlannedRole>,
        definitions: &mut InitialDefinitions,
        claimed: &mut HashSet<usize>,
    ) -> Result<(), ToDaeError> {
        while !self.pending.is_empty() {
            let before = definitions.len();
            self.claim_pass(flat, roles, definitions, claimed)?;
            if definitions.len() == before {
                break;
            }
        }
        Ok(())
    }
    fn claim_pass(
        &mut self,
        flat: &flat::Model,
        roles: &HashMap<VarName, PlannedRole>,
        definitions: &mut InitialDefinitions,
        claimed: &mut HashSet<usize>,
    ) -> Result<(), ToDaeError> {
        for candidate in std::mem::take(&mut self.pending) {
            let value = InitialReads {
                flat,
                roles,
                definitions,
            }
            .rewrite_expression(candidate.value);
            if !has_only_initial_definition_reads(flat, &value, roles, definitions) {
                self.pending.push(candidate);
                continue;
            }
            let definition = InitialDiscreteValue {
                value,
                span: candidate.span,
            };
            insert_initial_definition(definitions, candidate.target, definition)?;
            claimed.insert(candidate.row);
        }
        Ok(())
    }
}

struct InitialReads<'a> {
    flat: &'a flat::Model,
    roles: &'a HashMap<VarName, PlannedRole>,
    definitions: &'a InitialDefinitions,
}

impl ExpressionRewriter for InitialReads<'_> {
    // Shared calls keep their original owner. Lowering supplies the same
    // already checked value environment to each call's operands.
    fn rewrite_call_result(&mut self, id: rumoca_core::CallResultId, span: Span) -> Expression {
        Expression::CallResult { id, span }
    }

    fn rewrite_expression(&mut self, expression: &Expression) -> Expression {
        match expression {
            // An explicit initial definition seeds both current and pre.
            // A plain binding does not establish a left limit.
            Expression::BuiltinCall {
                function: BuiltinFunction::Pre,
                args,
                ..
            } => {
                if let [argument @ Expression::VarRef { name, .. }] = args.as_slice()
                    && self.definitions.contains_key(name.var_name())
                {
                    return argument.clone();
                }
                expression.clone()
            }
            Expression::VarRef {
                name, subscripts, ..
            } if subscripts.is_empty()
                && !self.definitions.contains_key(name.var_name())
                && matches!(
                    self.roles.get(name.var_name()),
                    Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
                ) =>
            {
                self.flat
                    .variables
                    .get(name.var_name())
                    .and_then(|variable| variable.binding.as_ref())
                    .filter(|binding| {
                        has_only_initial_definition_reads(
                            self.flat,
                            binding,
                            self.roles,
                            self.definitions,
                        )
                    })
                    .unwrap_or(expression)
                    .clone()
            }
            _ => self.walk_expression(expression),
        }
    }
}
