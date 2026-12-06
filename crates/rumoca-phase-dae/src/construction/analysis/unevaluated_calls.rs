//! MLS §8.3 function-call equations ToDAE cannot evaluate yet.
//!
//! Flatten turns `f(args);` in an equation section into an assertion whose
//! condition calls a generated `<f>__evaluated` function, whose algorithm
//! calls `f` and returns true (`flat::AssertEquation`, `evaluated_call` set). That
//! inner call reads no result, so the DAE owns it only as the assertions
//! [`super::function_checking_calls`] replays from `f`'s body. When `f` is
//! outside that contract (an output, impure, external, or a `for` in its
//! body), the call is not evaluated: its assertion and generated function are
//! removed and the call is reported, so the model still translates and the
//! report says what was not checked.

use std::borrow::Cow;

use super::*;

/// A function-call equation (MLS §8.3) whose function is not evaluated,
/// because its body is outside what ToDAE can replay as checks.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct UnevaluatedCallEquation {
    /// The called function.
    pub function: String,
    /// The call equation.
    pub span: rumoca_core::Span,
}

/// `flat` without the evaluated-call assertions whose generated function still
/// holds its unreplayed call, and one report per such call.
pub(super) fn split_unevaluated_calls(
    mut flat: Cow<'_, flat::Model>,
) -> (Cow<'_, flat::Model>, Vec<UnevaluatedCallEquation>) {
    let unreplayed: HashMap<rumoca_core::VarName, String> = flat
        .functions
        .iter()
        .filter_map(|(name, function)| {
            unreplayed_callee(function).map(|callee| (name.clone(), callee))
        })
        .collect();
    let pending = |assertion: &flat::AssertEquation| {
        assertion.evaluated_call
            && wrapper_name(assertion).is_some_and(|name| unreplayed.contains_key(name))
    };
    let any = flat
        .assert_equations
        .iter()
        .chain(&flat.initial_assert_equations)
        .any(pending);
    if !any {
        return (flat, Vec::new());
    }
    let mut reports = Vec::new();
    let mut dropped = HashSet::new();
    let model = flat.to_mut();
    for assertions in [
        &mut model.assert_equations,
        &mut model.initial_assert_equations,
    ] {
        assertions.retain(|assertion| {
            if !pending(assertion) {
                return true;
            }
            if let Some(name) = wrapper_name(assertion) {
                reports.push(UnevaluatedCallEquation {
                    function: unreplayed[name].clone(),
                    span: assertion.span,
                });
                dropped.insert(name.clone());
            }
            false
        });
    }
    // A generated function no assertion calls any more has no owner; another
    // assertion still calling it keeps it.
    let still_called: HashSet<rumoca_core::VarName> = model
        .assert_equations
        .iter()
        .chain(&model.initial_assert_equations)
        .filter_map(|assertion| wrapper_name(assertion).cloned())
        .collect();
    for name in dropped.difference(&still_called) {
        model.functions.shift_remove(name);
    }
    (flat, reports)
}

/// The generated function an evaluated-call assertion calls.
fn wrapper_name(assertion: &flat::AssertEquation) -> Option<&rumoca_core::VarName> {
    match &assertion.condition {
        rumoca_core::Expression::FunctionCall { name, .. } => Some(name.var_name()),
        _ => None,
    }
}

/// The callee of a statement call that reads no result and was not replayed,
/// if `function`'s body still holds one at its top level.
fn unreplayed_callee(function: &rumoca_core::Function) -> Option<String> {
    function.body.iter().find_map(|statement| match statement {
        rumoca_core::Statement::FunctionCall { comp, outputs, .. } if outputs.is_empty() => {
            Some(comp.var_name().as_str().to_string())
        }
        _ => None,
    })
}
