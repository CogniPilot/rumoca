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
        current: &CurrentEquations<'_>,
        definitions: &mut InitialDefinitions,
        claimed: &mut HashSet<usize>,
    ) -> Result<(), ToDaeError> {
        while !self.pending.is_empty() {
            let before = definitions.len();
            self.claim_pass(flat, roles, current, definitions, claimed)?;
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
        current: &CurrentEquations<'_>,
        definitions: &mut InitialDefinitions,
        claimed: &mut HashSet<usize>,
    ) -> Result<(), ToDaeError> {
        for candidate in std::mem::take(&mut self.pending) {
            let value = InitialReads {
                flat,
                roles,
                definitions,
                current,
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
    current: &'a CurrentEquations<'a>,
}

impl InitialReads<'_> {
    /// Follow plain, whole-coordinate equalities as long as the source has
    /// no initial definition of its own. The checked owner order proves the
    /// chain acyclic. Only a value satisfying the ordinary initialization
    /// read contract can replace the reference.
    fn current_value(&self, name: &VarName) -> Option<&Expression> {
        let mut source = name;
        loop {
            let value = self
                .flat
                .variables
                .get(source)?
                .binding
                .as_ref()
                .or_else(|| self.current.get(source).map(|value| value.as_ref()))?;
            if has_only_initial_definition_reads(self.flat, value, self.roles, self.definitions) {
                return Some(value);
            }
            let Expression::VarRef {
                name, subscripts, ..
            } = value
            else {
                return None;
            };
            if !subscripts.is_empty()
                || !matches!(
                    self.roles.get(name.var_name()),
                    Some(PlannedRole::DiscreteValue)
                )
            {
                return None;
            }
            source = name.var_name();
        }
    }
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
                self.current_value(name.var_name())
                    .unwrap_or(expression)
                    .clone()
            }
            _ => self.walk_expression(expression),
        }
    }
}
