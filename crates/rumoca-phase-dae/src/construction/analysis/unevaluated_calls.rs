//! MLS §8.3 function-call equations whose function ToDAE replays at model
//! level, or reports.
//!
//! Flatten turns `f(args);` in an equation section into an assertion whose
//! condition calls a generated `<f>__evaluated` function, whose algorithm
//! calls `f` and returns true (`flat::AssertEquation`, `evaluated_call` set).
//! That inner call reads no result, so inside the generated function the DAE
//! owns it only as the assertions [`super::function_checking_calls`] replays
//! from `f`'s body, and that replay refuses a `for`: a function's own inputs
//! have no value at translation.
//!
//! At model level they do. The call's arguments are the model's expressions,
//! so this pass replays `f` under the initial-algorithm checking-call
//! contract ([`super::initial_algorithms`]), which unrolls a `for` whose range
//! is parameter-evaluable, and folds the replayed `assert`/`if` statements
//! into assertion equations in the list the call came from. A call outside
//! that contract (an output, impure, external, a range that isn't
//! parameter-evaluable) is not evaluated: its assertion and generated function
//! are removed and the call is reported, so the model still translates and
//! the report says what was not checked.

use std::borrow::Cow;

use super::initial_algorithms::{
    assertion_call, checking_call, conjunction, expand_checking_call, guard_condition, negate,
    reject_unsupported_checking_call,
};
use super::*;
use rumoca_core::ExpressionRewriter;

/// A function-call equation (MLS §8.3) whose function is not evaluated,
/// because its body is outside what ToDAE can replay as checks. Reported once
/// per call site, however many instances repeat it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct UnevaluatedCallEquation {
    /// The called function.
    pub function: String,
    /// The call equation.
    pub span: rumoca_core::Span,
}

/// `flat` with each evaluated-call assertion whose generated function still
/// holds its unreplayed call replaced by the checks `f` raises at model level,
/// or removed and reported when `f` is outside the checking-call contract.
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
    if !flat
        .assert_equations
        .iter()
        .chain(&flat.initial_assert_equations)
        .any(pending)
    {
        return (flat, Vec::new());
    }
    let constants = ParameterBindings::evaluate(&flat)
        .map(|bindings| bindings.constants)
        .unwrap_or_else(|_| EvalContext::new());
    let replay = |assertions: &[flat::AssertEquation]| -> Vec<Option<Vec<flat::AssertEquation>>> {
        assertions
            .iter()
            .map(|assertion| {
                pending(assertion)
                    .then(|| replayed_at_model_level(&flat, assertion, &constants))
                    .flatten()
            })
            .collect()
    };
    let continuous = replay(&flat.assert_equations);
    let initial = replay(&flat.initial_assert_equations);
    let mut reports = Vec::new();
    let mut retired = HashSet::new();
    let model = flat.to_mut();
    for (assertions, replays) in [
        (&mut model.assert_equations, continuous),
        (&mut model.initial_assert_equations, initial),
    ] {
        let mut kept = Vec::with_capacity(assertions.len());
        for (assertion, replayed) in std::mem::take(assertions).into_iter().zip(replays) {
            let wrapper = wrapper_name(&assertion)
                .filter(|name| assertion.evaluated_call && unreplayed.contains_key(*name))
                .cloned();
            match (wrapper, replayed) {
                (None, _) => kept.push(assertion),
                (Some(name), Some(checks)) => {
                    kept.extend(checks);
                    retired.insert(name);
                }
                (Some(name), None) => {
                    report_once(
                        &mut reports,
                        UnevaluatedCallEquation {
                            function: unreplayed[&name].clone(),
                            span: assertion.span,
                        },
                    );
                    retired.insert(name);
                }
            }
        }
        *assertions = kept;
    }
    // A generated function no assertion calls any more has no owner; another
    // assertion still calling it keeps it.
    let still_called: HashSet<rumoca_core::VarName> = model
        .assert_equations
        .iter()
        .chain(&model.initial_assert_equations)
        .filter_map(|assertion| wrapper_name(assertion).cloned())
        .collect();
    for name in retired.difference(&still_called) {
        model.functions.shift_remove(name);
    }
    (flat, reports)
}

/// Adds `report` unless its call site is already reported: every instance of
/// a class repeats its call equation at the same source span.
fn report_once(reports: &mut Vec<UnevaluatedCallEquation>, report: UnevaluatedCallEquation) {
    if !reports.contains(&report) {
        reports.push(report);
    }
}

/// The checks `assertion`'s call raises, replayed with the call's own
/// arguments, or `None` when the callee is outside the checking-call contract.
fn replayed_at_model_level(
    flat: &flat::Model,
    assertion: &flat::AssertEquation,
    constants: &EvalContext,
) -> Option<Vec<flat::AssertEquation>> {
    let wrapper = flat.functions.get(wrapper_name(assertion)?)?;
    let rumoca_core::Statement::FunctionCall { comp, span, .. } = wrapper.body.first()? else {
        return None;
    };
    let (guard, rumoca_core::Expression::FunctionCall { args, .. }) =
        assertion.asserting_call_parts()?
    else {
        return None;
    };
    let statement = rumoca_core::Statement::FunctionCall {
        comp: comp.clone(),
        args: args.clone(),
        outputs: Vec::new(),
        span: *span,
    };
    let call = checking_call(flat, &statement)?;
    reject_unsupported_checking_call(&call).ok()?;
    let replayed = expand_checking_call(&call, constants).ok()?;
    let mut checks = Vec::new();
    // A call in an if-equation branch checks only while its branch is taken.
    fold_checks(flat, &replayed, guard, &assertion.origin, &mut checks)?;
    let mut strings = StringConstants { constants };
    for check in &mut checks {
        check.message = strings.rewrite_expression(&check.message);
    }
    Some(checks)
}

/// Fold a message's String constants into literals. A replayed message reads
/// the call's arguments, so it can name an element of a constant String array
/// (`Medium.substanceNames[1]` in checkBoundary's message), which an event
/// message (Solve lowering) takes only as a literal. A read that is not a
/// translation-time String is left as it is.
struct StringConstants<'constants> {
    constants: &'constants EvalContext,
}

impl ExpressionRewriter for StringConstants<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_expression(&mut self, expression: &Expression) -> Expression {
        if let Expression::VarRef { span, .. } | Expression::Index { span, .. } = expression
            && let Ok(EvalValue::String(text)) = eval_expr(expression, self.constants)
        {
            return Expression::Literal {
                value: rumoca_core::Literal::String(text),
                span: *span,
            };
        }
        self.walk_expression(expression)
    }
}

/// Fold replayed `assert`/`if` statements into assertion equations, each
/// asserting `guard implies condition` with its branch's guard (MLS §11.5: a
/// branch runs when every earlier condition is false and its own is true).
fn fold_checks(
    flat: &flat::Model,
    statements: &[rumoca_core::Statement],
    guard: Option<&Expression>,
    origin: &flat::EquationOrigin,
    checks: &mut Vec<flat::AssertEquation>,
) -> Option<()> {
    for statement in statements {
        if let Some(assertion) = assertion_call(flat, statement) {
            checks.push(flat::AssertEquation::new(
                guard_condition(guard, assertion.condition.clone(), assertion.span),
                assertion.message.clone(),
                assertion.level.cloned(),
                assertion.span,
                origin.clone(),
            ));
            continue;
        }
        match statement {
            rumoca_core::Statement::Empty { .. } => {}
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                span,
            } => {
                let mut earlier: Vec<Expression> = Vec::new();
                for block in cond_blocks {
                    let terms = guard
                        .cloned()
                        .into_iter()
                        .chain(earlier.iter().cloned())
                        .chain(std::iter::once(block.cond.clone()))
                        .collect();
                    fold_checks(
                        flat,
                        &block.stmts,
                        conjunction(terms, *span).as_ref(),
                        origin,
                        checks,
                    )?;
                    earlier.push(negate(&block.cond, *span));
                }
                if let Some(fallback) = else_block {
                    let terms = guard.cloned().into_iter().chain(earlier).collect();
                    fold_checks(
                        flat,
                        fallback,
                        conjunction(terms, *span).as_ref(),
                        origin,
                        checks,
                    )?;
                }
            }
            _ => return None,
        }
    }
    Some(())
}

/// The generated function an evaluated-call assertion calls.
fn wrapper_name(assertion: &flat::AssertEquation) -> Option<&rumoca_core::VarName> {
    match assertion.asserting_call_parts()?.1 {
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
