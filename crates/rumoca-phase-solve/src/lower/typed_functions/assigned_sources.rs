//! Source-owned diagnostics for checked reads on the executed path.

use super::*;

#[derive(Clone, Copy)]
pub enum FunctionAssertionMessage<'dae> {
    Expression(dae::ExprId<'dae>),
    UnassignedValue(dae::FunctionValueId<'dae>),
    /// A checked read of a parameter that arrived absent (#686).
    UnassignedParameter(dae::FunctionParameterId<'dae>),
    EmptyIndex,
}

impl<'dae> FunctionAssertionMessage<'dae> {
    pub fn expression(self) -> Option<dae::ExprId<'dae>> {
        match self {
            Self::Expression(expression) => Some(expression),
            Self::UnassignedValue(_) | Self::UnassignedParameter(_) | Self::EmptyIndex => None,
        }
    }

    pub fn literal(self, view: dae::DaeView<'dae>) -> Option<String> {
        match self {
            Self::Expression(expression) => match view.expression(expression)?.operation() {
                dae::ExpressionOperation::Literal(dae::DaeLiteral::String(message)) => {
                    Some(message.clone())
                }
                _ => None,
            },
            Self::EmptyIndex => Some("Index out of bounds for an empty array".to_owned()),
            Self::UnassignedValue(value) => {
                let source = view
                    .function(value.function())?
                    .values()
                    .find(|source| source.id() == value)?;
                Some(format!("`{}` is used without a value", source.name()))
            }
            Self::UnassignedParameter(parameter) => {
                let source = view
                    .function(parameter.function())?
                    .parameters()
                    .find(|source| source.id() == parameter)?;
                Some(format!("`{}` is used without a value", source.name()))
            }
        }
    }
}

#[derive(Clone, Copy)]
pub(super) enum FunctionAssertionCondition<'dae> {
    Expression(dae::ExprId<'dae>),
    Assigned {
        conditional: dae::FunctionConditionalBodyView<'dae>,
        value: dae::FunctionValueId<'dae>,
    },
    /// The predicate is produced at a checked read in its own branch.
    CheckedRead,
}

impl<'dae> FunctionAssertionCondition<'dae> {
    pub(super) fn inputs(self) -> Vec<dae::ExprId<'dae>> {
        match self {
            Self::Expression(expression) => vec![expression],
            Self::Assigned { conditional, value } => {
                let mut inputs = Vec::new();
                conditional.visit_value_inputs(value, |input| inputs.push(input));
                inputs
            }
            Self::CheckedRead => Vec::new(),
        }
    }
}

pub(super) fn retain_required_states<'dae>(
    view: dae::DaeView<'dae>,
    statements: impl Iterator<Item = dae::FunctionStatementView<'dae>>,
    owners: &mut HashMap<dae::FunctionConditionalId<'dae>, assertions::ConditionalStatements<'dae>>,
) -> Result<(), solve::SolveProgramConstructionError> {
    for statement in statements {
        match statement {
            // A carried state (#686) leaves the owner as a state output, so its
            // conditional must publish it exactly like a checked one.
            dae::FunctionStatementView::RequireAssigned {
                conditional, value, ..
            }
            | dae::FunctionStatementView::CarryAssigned {
                conditional, value, ..
            } => {
                retain_state_source(view, conditional, value, owners)?;
            }
            dae::FunctionStatementView::Conditional { conditional } => {
                for branch in conditional
                    .branches()
                    .chain(std::iter::once(conditional.fallback()))
                {
                    retain_required_states(view, branch.statements(), owners)?;
                }
            }
            dae::FunctionStatementView::For { statements, .. } => {
                retain_required_states(view, statements, owners)?
            }
            _ => {}
        }
    }
    Ok(())
}

fn retain_state_source<'dae>(
    view: dae::DaeView<'dae>,
    source: dae::FunctionConditionalBodyView<'dae>,
    value: dae::FunctionValueId<'dae>,
    owners: &mut HashMap<dae::FunctionConditionalId<'dae>, assertions::ConditionalStatements<'dae>>,
) -> Result<(), solve::SolveProgramConstructionError> {
    let owner = owners
        .get_mut(&source.id())
        .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
    if owner.states.contains(&value) {
        return Ok(());
    }
    owner.states.push(value);
    for branch in source.branches().chain(std::iter::once(source.fallback())) {
        if let Some(dae::FunctionAssignedState::Conditional { owner, value }) =
            branch.outgoing(value)
        {
            let source = view
                .function_conditional(owner)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
            retain_state_source(view, source, value, owners)?;
        }
    }
    Ok(())
}
