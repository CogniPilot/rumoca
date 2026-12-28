//! Immutable Integer literal facts available before the first summary walk.
use super::{FunctionFrame, HashMap, IntegerBinding, dae};
use std::sync::Arc;

#[derive(Default)]
pub(super) struct Profiles {
    model_calls: HashMap<u32, Arc<[IntegerBinding]>>,
    forwarded: HashMap<u32, Forwarded>,
}

struct Forwarded {
    caller: Arc<[IntegerBinding]>,
    inputs: Arc<[IntegerBinding]>,
}

pub(super) const SMALL_PROFILE: usize = 64;
const TABLE_PROFILE: usize = 4096;

impl Profiles {
    pub(super) fn for_call<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        call: dae::ExprId<'dae>,
        inputs: &[dae::ExprId<'dae>],
        caller: Option<&FunctionFrame<'dae>>,
    ) -> Arc<[IntegerBinding]> {
        let width = view
            .expression(call)
            .unwrap()
            .value_type()
            .scalar_count()
            .unwrap_or(1);
        let limit = if width > SMALL_PROFILE {
            TABLE_PROFILE
        } else {
            SMALL_PROFILE
        };
        // A model call has a fixed actual expression list. Only immutable
        // literals can issue entries without an enclosing function frame.
        if caller.is_none() {
            return Arc::clone(
                self.model_calls
                    .entry(call.index())
                    .or_insert_with(|| arguments(view, inputs, None, limit).into()),
            );
        }
        // Retain at most one caller profile per wide nested call. A new
        // invocation with different facts must substitute all inputs again.
        if let Some(FunctionFrame::Summary { integers, .. }) = caller
            && limit > SMALL_PROFILE
            && integers.len() > SMALL_PROFILE
        {
            if let Some(known) = self.forwarded.get(&call.index())
                && known.caller == *integers
            {
                return Arc::clone(&known.inputs);
            }
            let facts: Arc<[_]> = arguments(view, inputs, caller, limit).into();
            self.forwarded.insert(
                call.index(),
                Forwarded {
                    caller: Arc::clone(integers),
                    inputs: Arc::clone(&facts),
                },
            );
            return facts;
        }
        arguments(view, inputs, caller, SMALL_PROFILE).into()
    }
}

pub(super) fn lookup(bindings: &[IntegerBinding], parameter: u32, scalar: usize) -> Option<i64> {
    let index = bindings
        .binary_search_by_key(&(parameter, scalar), |b| (b.parameter, b.scalar))
        .ok()?;
    Some(bindings[index].value)
}

/// A bounded set of literal cells; all remaining facts retain lazy discovery.
/// No parameter binding, runtime value or function execution proves a literal.
pub(super) fn arguments<'dae>(
    view: dae::DaeView<'dae>,
    arguments: &[dae::ExprId<'dae>],
    caller: Option<&FunctionFrame<'dae>>,
    limit: usize,
) -> Vec<IntegerBinding> {
    let mut result = Vec::new();
    for (parameter, &argument) in arguments.iter().enumerate() {
        let node = view
            .expression(argument)
            .expect("checked call argument resolves");
        if node.value_type().scalar_type() != dae::ScalarType::Integer {
            continue;
        }
        let count = node
            .value_type()
            .scalar_count()
            .expect("checked Integer argument has fixed shape");
        if result.len().saturating_add(count) > limit {
            continue;
        }
        // A plain forwarded input can reuse the caller's proven cells.
        // The new profile still uses the callee's argument order.
        if let Some(FunctionFrame::Summary { function, integers }) = caller
            && let dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                input,
            )) = node.operation()
            && input.function() == *function
        {
            result.extend(
                integers
                    .iter()
                    .filter(|fact| fact.parameter == input.ordinal())
                    .map(|fact| IntegerBinding {
                        parameter: u32::try_from(parameter)
                            .expect("checked argument ordinal fits u32"),
                        ..*fact
                    }),
            );
            continue;
        }
        for scalar in 0..count {
            if let Some(value) = integer(view, argument, scalar) {
                result.push(IntegerBinding {
                    parameter: u32::try_from(parameter).expect("checked argument ordinal fits u32"),
                    scalar,
                    value,
                });
            }
        }
    }
    result
}

fn integer<'dae>(
    view: dae::DaeView<'dae>,
    mut expression: dae::ExprId<'dae>,
    mut scalar: usize,
) -> Option<i64> {
    loop {
        match view.expression(expression)?.operation() {
            dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(value)) => {
                return (scalar == 0).then_some(*value);
            }
            dae::ExpressionOperation::Array(elements) => {
                let first = elements.get(0)?;
                let width = view.expression(first)?.value_type().scalar_count()?;
                if width == 0 {
                    return None;
                }
                expression = elements.get(scalar / width)?;
                scalar %= width;
            }
            _ => return None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceMap, Span, VarName};

    #[test]
    fn only_literal_cells_issue_profiles_and_large_or_tunable_arguments_stay_lazy() {
        let mut sources = SourceMap::new();
        let source = sources.add(
            "literal_profiles.mo",
            "Integer arrays and a tunable parameter",
        );
        let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, 10)).unwrap();
        let mut arguments = Vec::new();
        let model = dae::Dae::construct(sources, |model| {
            let integer = model.types(|types| {
                types.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at)
            })?;
            let values = model.expressions(|expressions| {
                let one = expressions.at(at).literal(dae::DaeLiteral::Integer(1))?;
                let three = expressions.at(at).literal(dae::DaeLiteral::Integer(3))?;
                let small = expressions.at(at).array([one, three])?;
                let large = expressions.at(at).array(vec![one; 65])?;
                let nine = expressions.at(at).literal(dae::DaeLiteral::Integer(9))?;
                Ok([small, large, nine])
            })?;
            let parameter = model.variables(|variables| {
                variables.parameter(
                    VarName::new("p"),
                    integer,
                    at,
                    dae::VariableAttributes {
                        binding: Some(values[2]),
                        is_tunable: true,
                        ..Default::default()
                    },
                )
            })?;
            let tunable = model.expressions(|expressions| {
                expressions
                    .at(at)
                    .coordinate(dae::CoordinateInput::Parameter(parameter))
            })?;
            arguments.extend(values.into_iter().chain([tunable]).map(|id| id.index()));
            Ok(())
        })
        .unwrap();
        model.inspect(|view| {
            let arguments = arguments
                .iter()
                .map(|id| view.expression_id(*id as usize).unwrap())
                .collect::<Vec<_>>();
            assert_eq!(
                super::arguments(view, &arguments, None, 64),
                vec![
                    IntegerBinding {
                        parameter: 0,
                        scalar: 0,
                        value: 1
                    },
                    IntegerBinding {
                        parameter: 0,
                        scalar: 1,
                        value: 3
                    },
                    IntegerBinding {
                        parameter: 2,
                        scalar: 0,
                        value: 9
                    },
                ]
            );
        });
    }
}
