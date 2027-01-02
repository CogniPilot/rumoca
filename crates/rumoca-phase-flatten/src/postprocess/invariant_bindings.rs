//! Specialize fixed bindings after exact occurrence canonicalization.

mod initial_algorithms;
mod initial_arrays;
mod power_domain;

use std::borrow::Cow;
use std::cell::OnceCell;

use rumoca_core::{
    BuiltinFunction, CallResultId, DefId, Expression, ExpressionRewriter, ExpressionVisitor,
    FallibleExpressionRewriter, Function, IndexBinderProvenance, InstanceId, Literal, Reference,
    Span, Statement, StatementRewriter, Subscript, Variability,
};
use rumoca_eval_flat::constant::TranslationInventory;
use rumoca_eval_flat::constant::{DeferredParameterSource, EvalEnvironment, Value, eval_expr};
use rumoca_ir_flat as flat;
use rumoca_ir_flat::visitor::StatementVisitor;
use rustc_hash::{FxHashMap, FxHashSet};

use crate::Context;

/// Fold the invariant bindings SPEC_0040 FLAT-C01 proves into their values.
pub(crate) fn fold_invariant_bindings(
    flat: &mut flat::Model,
    ctx: &Context,
) -> Result<(), crate::FlattenError> {
    let mut evaluator = BindingEvaluator::new(flat, ctx);
    for variable in flat.variables.values() {
        evaluator.value(variable.instance_id, BindingUse::Definition);
    }
    power_domain::validate(&mut evaluator)?;
    let initial = flat
        .initial_equations
        .iter()
        .enumerate()
        .filter_map(|(index, equation)| {
            evaluator
                .specialize_initial_definition(equation)
                .map(|residual| (index, residual))
        })
        .collect::<Vec<_>>();
    let algorithms = evaluator.specialize_algorithms(&flat.algorithms);
    let initialization = evaluator.specialize_algorithms(&flat.initial_algorithms);
    let assertions = evaluator.assertion_relations(&flat.assert_equations);
    let initial_assertions = evaluator.assertion_relations(&flat.initial_assert_equations);
    let compared = assertions.iter().chain(&initial_assertions);
    let compared = evaluator.closed_over_bindings(compared.flat_map(|fixed| &fixed.compared));
    let mut specialized = evaluator.specialized;
    let mut string_bound = evaluator.string_bound;
    string_bound.extend(compared);
    for variable in flat.variables.values_mut() {
        // Its value is fixed here, so it is not tunable either: setting it
        // at run time would change nothing (MLS §18.3 Evaluate).
        if string_bound.contains(&variable.instance_id) {
            variable.evaluate = true;
        }
        let Some(binding) = variable.binding.as_ref() else {
            continue;
        };
        let Some(folded) = specialized.remove(&variable.instance_id) else {
            continue;
        };
        // A start value that restates the binding is the same value.
        if variable
            .start
            .as_ref()
            .is_some_and(|start| start.semantically_eq_ignoring_spans(binding))
        {
            variable.start = Some(folded.clone());
        }
        variable.binding = Some(folded);
    }
    for (index, residual) in initial {
        flat.initial_equations[index].residual = residual;
    }
    for (index, statements) in algorithms {
        flat.algorithms[index].statements = statements;
    }
    for fixed in assertions {
        flat.assert_equations[fixed.index].condition = fixed.condition;
    }
    for fixed in initial_assertions {
        flat.initial_assert_equations[fixed.index].condition = fixed.condition;
    }
    let pure = ctx.translation.without_files();
    let inventory = FunctionInventory::new(flat, &pure);
    let decided = initial_algorithms::decide_string_initial_algorithms(flat, &inventory)?;
    // A fully decidable initial algorithm needs the original String reads
    // as evidence. Its complete result supersedes any partial rewrite.
    for (index, statements) in initialization {
        flat.initial_algorithms[index].statements = statements;
    }
    initial_algorithms::apply(flat, decided);
    Ok(())
}

/// An assertion condition whose String relations translation decided.
struct FixedAssertion {
    index: usize,
    condition: Expression,
    /// The parameters those relations compare. Their values are part of the
    /// decision, so none of them is tunable (MLS §18.3 Evaluate).
    compared: Vec<InstanceId>,
}

/// Translation reads may run only in bindings. A model algorithm or an
/// assertion can use proven Strings and closed pure calls without file access.
enum StringScope<'e, 'flat> {
    Binding(&'e mut BindingEvaluator<'flat>),
    Model(&'e BindingEvaluator<'flat>),
}

struct FixedStringOperations<'e, 'flat> {
    scope: StringScope<'e, 'flat>,
    changed: bool,
    /// The variables that the relations decided in a model read.
    compared: Vec<InstanceId>,
}

impl StatementRewriter for FixedStringOperations<'_, '_> {}

impl ExpressionRewriter for FixedStringOperations<'_, '_> {
    fn rewrite_expression(&mut self, expr: &Expression) -> Expression {
        if matches!(expr, Expression::Binary { op, .. } if op.is_relational())
            && let Some(closed) = match &mut self.scope {
                StringScope::Binding(evaluator) => evaluator.rewrite_expression(expr).ok(),
                StringScope::Model(evaluator) => {
                    Some(CachedStrings(evaluator).rewrite_expression(expr))
                }
            }
            && let Some(result) = super::constant_substituter::literal_string_relation(&closed)
        {
            if let StringScope::Model(evaluator) = &self.scope {
                self.compared.extend(evaluator.variable_reads(expr));
            }
            self.changed = true;
            return result;
        }
        if let StringScope::Binding(evaluator) = &mut self.scope
            && let Expression::FunctionCall { name, .. } = expr
            && let Some(function) = evaluator.functions.resolved_function(name)
            && function.body_is_pure()
            // MLS §12.4.3: a call in expression position selects its first result.
            && matches!(function.outputs.as_slice(), [output, ..] if output.dimensions().is_empty())
            && evaluator.reads_string_value(expr)
            && let Ok(closed) = evaluator.rewrite_expression(expr)
            && let Some(value) = evaluator.functions.pure_value(&closed)
            && let Some(result) = expr.span().and_then(|span| evaluator.functions.binding(&value, span, true))
        {
            self.changed = true;
            return result;
        }
        self.walk_expression(expr)
    }

    // Keep the shared call's occurrence intact, as in BindingEvaluator.
    fn rewrite_call_result(&mut self, id: rumoca_core::CallResultId, span: Span) -> Expression {
        Expression::CallResult { id, span }
    }
}

/// Substitute only complete scalar strings when testing whether a relation
/// is literal. In particular no run-time subscript is evaluated here.
struct CachedStrings<'e, 'flat>(&'e BindingEvaluator<'flat>);

impl ExpressionRewriter for CachedStrings<'_, '_> {
    // Model relations can compare a pure String result. Use the exact
    // function occurrence and interpreter with no translation file access.
    // Preserve live inputs, unsupported calls and all undecided effects.
    fn rewrite_expression(&mut self, expr: &Expression) -> Expression {
        let closed = self.walk_expression(expr);
        if let Expression::FunctionCall {
            name,
            args,
            span,
            is_constructor: false,
        } = &closed
            && args
                .iter()
                .all(|arg| matches!(arg, Expression::Literal { .. }))
            && let Some(function) = self.0.functions.resolved_function(name)
            && function.body_is_pure()
            && let Some(output) = function.outputs.first()
            && output.dimensions().is_empty()
            && output.effective_type.canonical_type() == self.0.flat.predefined_types.string
            && let Some(Value::String(text)) = self.0.functions.pure_value(&closed)
        {
            return Expression::Literal {
                value: Literal::String(text),
                span: *span,
            };
        }
        closed
    }

    fn rewrite_var_ref_expression(
        &mut self,
        name: &Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Expression {
        if subscripts.is_empty()
            && let Some(id) = self.0.exact_variable(name)
            && let Some(Some(Value::String(text))) = self.0.values.get(&id)
        {
            return Expression::Literal {
                value: Literal::String(text.clone()),
                span,
            };
        }
        self.walk_var_ref_expression(name, subscripts, span)
    }

    fn rewrite_call_result(&mut self, id: rumoca_core::CallResultId, span: Span) -> Expression {
        Expression::CallResult { id, span }
    }
}

#[derive(Clone, Copy)]
enum BindingUse {
    Definition,
    Operand,
}

struct BindingEvaluator<'a> {
    flat: &'a flat::Model,
    variables: FxHashMap<InstanceId, Option<&'a flat::Variable>>,
    functions: FunctionInventory<'a>,
    // None also marks an evaluation in progress, so cyclic bindings cannot fold.
    values: FxHashMap<InstanceId, Option<Value>>,
    // Replacements include expressions that still read tunable parameters.
    // Only the separate value cache authorizes transitive substitution.
    specialized: FxHashMap<InstanceId, Expression>,
    /// Non-String parameters evaluated here only because their binding reads
    /// a String's value.
    string_bound: FxHashSet<InstanceId>,
    dimension_inputs: OnceCell<FxHashSet<InstanceId>>,
    comprehension_binders: Vec<DefId>,
}

impl<'a> BindingEvaluator<'a> {
    fn new(flat: &'a flat::Model, ctx: &'a Context) -> Self {
        let mut variables = FxHashMap::default();
        for variable in flat.variables.values() {
            variables
                .entry(variable.instance_id)
                .and_modify(|entry| *entry = None)
                .or_insert(Some(variable));
        }
        Self {
            flat,
            variables,
            functions: FunctionInventory::new(flat, &ctx.translation),
            values: FxHashMap::default(),
            specialized: FxHashMap::default(),
            string_bound: FxHashSet::default(),
            dimension_inputs: OnceCell::new(),
            comprehension_binders: Vec::new(),
        }
    }

    // An already selected dimension fixes its inputs (DAE-C22). Use them
    // on demand without rewriting their bindings or changing Evaluate.
    fn dimension_input(&self, variable: &flat::Variable) -> bool {
        matches!(variable.variability, Variability::Parameter(_))
            && !variable.evaluate_refused
            && variable.dims.is_empty()
            && self
                .dimension_inputs
                .get_or_init(|| {
                    self.flat
                        .parameter_branch_selections
                        .iter()
                        .filter(|selection| {
                            selection.kind == flat::StructuralParameterUse::ArrayDimension
                        })
                        .flat_map(|selection| selection.declared_references(self.flat))
                        .map(|name| self.flat.variables[&name].instance_id)
                        .collect()
                })
                .contains(&variable.instance_id)
    }

    fn value(&mut self, id: InstanceId, usage: BindingUse) -> Option<Value> {
        if let Some(value) = self.values.get(&id) {
            return value.clone();
        }
        let variable = self.variables.get(&id).copied().flatten()?;
        // The runtime owns no String storage (SPEC_0022 ALG-015), so a
        // String parameter is its declared value, and a parameter whose
        // binding reads a String's value can only be evaluated here.
        let reads_string_value = matches!(variable.variability, Variability::Parameter(_))
            && !self.is_string(variable)
            && variable
                .binding
                .as_ref()
                .is_some_and(|binding| self.reads_string_value(binding));
        let invariant = match variable.variability {
            Variability::Constant(_) => true,
            Variability::Parameter(_) => {
                variable.evaluate || self.is_string(variable) || reads_string_value
            }
            _ => false,
        };
        if variable.fixed_uniform() == Some(false)
            || !(invariant
                || matches!(usage, BindingUse::Operand) && self.dimension_input(variable))
        {
            return None;
        }
        self.values.insert(id, None);
        let value = self.evaluate_binding(variable, invariant, reads_string_value);
        self.values.insert(id, value.clone());
        value
    }

    fn evaluate_binding(
        &mut self,
        variable: &flat::Variable,
        specialize: bool,
        reads_string_value: bool,
    ) -> Option<Value> {
        let id = variable.instance_id;
        let binding = variable.binding.as_ref()?;
        // An array binding stays symbolic unless it reads a String: Solve
        // owns no String storage, so only translation can evaluate it.
        if !variable.dims.is_empty() && !self.reads_string(binding) {
            return None;
        }
        let Ok(closed) = self.rewrite_expression(binding) else {
            if reads_string_value && let Some(replacement) = self.specialize_strings(binding) {
                self.specialized.insert(id, replacement);
            }
            return None;
        };
        let mut value = eval_expr(&closed, &self.functions).ok()?;
        // An Integer literal bound to a Real constant is promoted at the
        // declaration boundary. Its uses must retain that Real type.
        if let Value::Integer(n) = value
            && self
                .flat
                .effective_types
                .get(&variable.type_id)
                .is_some_and(|ty| ty.canonical_type() == self.flat.predefined_types.real)
        {
            value = Value::Real(n as f64);
        }
        if !specialize {
            return Some(value);
        }
        let replacement =
            self.functions
                .binding(&value, binding.span()?, variable.dims.is_empty())?;
        self.specialized.insert(id, replacement);
        if reads_string_value && !variable.evaluate {
            self.string_bound.insert(id);
        }
        Some(value)
    }

    fn specialize_strings(&mut self, expr: &Expression) -> Option<Expression> {
        let mut operations = FixedStringOperations {
            scope: StringScope::Binding(self),
            changed: false,
            compared: Vec::new(),
        };
        let replacement = operations.rewrite_expression(expr);
        operations.changed.then_some(replacement)
    }

    fn specialize_algorithms(
        &mut self,
        algorithms: &[flat::Algorithm],
    ) -> Vec<(usize, Vec<Statement>)> {
        algorithms
            .iter()
            .enumerate()
            .filter_map(|(index, algorithm)| {
                let mut reads = self.string_reads(true);
                let needs_rewrite = algorithm.statements.iter().any(|statement| {
                    reads.visit_statement(statement);
                    reads.found
                });
                if !needs_rewrite {
                    return None;
                }
                let mut operations = FixedStringOperations {
                    scope: StringScope::Model(self),
                    changed: false,
                    compared: Vec::new(),
                };
                let mut statements = operations.rewrite_statements(&algorithm.statements);
                let relations = operations.changed;
                let initial = self.specialize_initial_array(&mut statements).is_some();
                (relations || initial).then_some((index, statements))
            })
            .collect()
    }

    /// The conditions whose String relations translation decides. The runtime
    /// owns no String storage, so a relation left in a condition cannot be
    /// evaluated there, whatever guards it (MLS §8.3.7).
    fn assertion_relations(&self, assertions: &[flat::AssertEquation]) -> Vec<FixedAssertion> {
        if assertions.is_empty() {
            return Vec::new();
        }
        assertions
            .iter()
            .enumerate()
            .filter(|(_, assertion)| self.reads_string_value(&assertion.condition))
            .filter_map(|(index, assertion)| {
                let mut operations = FixedStringOperations {
                    scope: StringScope::Model(self),
                    changed: false,
                    compared: Vec::new(),
                };
                let condition = operations.rewrite_expression(&assertion.condition);
                operations.changed.then_some(FixedAssertion {
                    index,
                    condition,
                    compared: operations.compared,
                })
            })
            .collect()
    }

    /// The model variables `expression` reads.
    fn variable_reads(&self, expression: &Expression) -> Vec<InstanceId> {
        let mut found = Vec::new();
        expression.contains_subexpression(self.flat, |part| {
            if let Expression::VarRef { name, .. } = part {
                found.extend(self.exact_variable(name));
            }
            false
        });
        found
    }

    /// `variables` with every variable their bindings read.
    fn closed_over_bindings<'v>(
        &self,
        variables: impl Iterator<Item = &'v InstanceId>,
    ) -> rustc_hash::FxHashSet<InstanceId> {
        let mut closed = rustc_hash::FxHashSet::default();
        let mut pending = variables.copied().collect::<Vec<_>>();
        while let Some(id) = pending.pop() {
            if closed.insert(id)
                && let Some(variable) = self.variables.get(&id).copied().flatten()
                && let Some(binding) = &variable.binding
            {
                pending.extend(self.variable_reads(binding));
            }
        }
        closed
    }

    fn exact_variable(&self, name: &Reference) -> Option<InstanceId> {
        let id = name.instance_id()?;
        let variable = self.variables.get(&id).copied().flatten()?;
        let declaration = variable.component_ref.as_ref()?.target_def_id();
        (name.component_ref()?.target_def_id() == declaration).then_some(id)
    }

    fn specialize_initial_definition(&mut self, equation: &flat::Equation) -> Option<Expression> {
        let flat::source_view::SourceEquationSides::Equality { left, right } =
            equation.source_presentation().sides()
        else {
            return None;
        };
        let parameter = |expr: &Expression| {
            let Expression::VarRef {
                name, subscripts, ..
            } = expr
            else {
                return false;
            };
            let Some(variable) = name
                .instance_id()
                .and_then(|id| self.variables.get(&id).copied().flatten())
            else {
                return false;
            };
            subscripts.is_empty()
                && matches!(variable.variability, Variability::Parameter(_))
                && variable.fixed_uniform() == Some(false)
        };
        if !(parameter(left) || parameter(right)) || !self.reads_string_value(&equation.residual) {
            return None;
        }
        self.specialize_strings(&equation.residual)
    }

    fn is_string(&self, variable: &flat::Variable) -> bool {
        self.flat
            .effective_types
            .get(&variable.type_id)
            .is_some_and(|effective| {
                effective.canonical_type() == self.flat.predefined_types.string
            })
    }

    fn string_reads(&self, values_only: bool) -> StringReads<'_, 'a> {
        StringReads {
            evaluator: self,
            values_only,
            found: false,
            calls: rumoca_core::CallResultWalk::new(self.flat),
        }
    }

    fn reads_string(&self, expression: &Expression) -> bool {
        let mut reads = self.string_reads(false);
        reads.visit_expression(expression);
        reads.found
    }

    /// Whether an expression reads a String's value: a String read only for
    /// its shape (`size(substanceNames, 1)`) has a value Solve can evaluate.
    fn reads_string_value(&self, expression: &Expression) -> bool {
        let mut reads = self.string_reads(true);
        reads.visit_expression(expression);
        reads.found
    }

    /// The value of a proven reference, selected by its literal subscripts.
    fn reference_value(&mut self, id: InstanceId, subscripts: &[Subscript]) -> Option<Value> {
        let mut value = self.value(id, BindingUse::Operand)?;
        for subscript in subscripts {
            let index = match subscript {
                Subscript::Index { value, .. } => *value,
                Subscript::Expr { expr, .. } => {
                    let expr = self.rewrite_expression(expr).ok()?;
                    self.functions.pure_value(&expr)?.as_integer()?
                }
                Subscript::Colon { .. } => return None,
            };
            let Value::Array(elements) = value else {
                return None;
            };
            value = elements
                .into_iter()
                .nth(usize::try_from(index.checked_sub(1)?).ok()?)?;
        }
        Some(value)
    }
}

/// Fold finite scalar values and arrays of representable elements.
fn is_foldable(value: &Value, scalar: bool) -> bool {
    match value {
        Value::Real(value) => value.is_finite(),
        Value::Integer(_) | Value::Bool(_) | Value::String(_) | Value::Enum(..) => true,
        Value::Array(elements) => {
            !scalar && elements.iter().all(|element| is_foldable(element, false))
        }
        Value::Record(_) => false,
    }
}

/// Whether an expression reads a String literal or a String variable.
struct StringReads<'e, 'a> {
    evaluator: &'e BindingEvaluator<'a>,
    /// Skip the operands of `size` and `ndims`, which read a shape only.
    values_only: bool,
    found: bool,
    /// A field read of a shared call reads what the call's arguments read.
    calls: rumoca_core::CallResultWalk<'a>,
}

impl StatementVisitor for StringReads<'_, '_> {}

impl ExpressionVisitor for StringReads<'_, '_> {
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }

    fn visit_expression(&mut self, expr: &Expression) {
        if self.found {
            return;
        }
        match expr {
            Expression::Literal {
                value: Literal::String(_),
                ..
            } => self.found = true,
            Expression::VarRef { name, .. }
                if name
                    .instance_id()
                    .and_then(|id| self.evaluator.variables.get(&id).copied().flatten())
                    .is_some_and(|variable| self.evaluator.is_string(variable)) =>
            {
                self.found = true;
            }
            Expression::FunctionCall { name, .. }
                if self
                    .evaluator
                    .functions
                    .resolved_function(name)
                    .and_then(|function| function.outputs.first())
                    .is_some_and(|output| {
                        output.effective_type.canonical_type()
                            == self.evaluator.flat.predefined_types.string
                    }) =>
            {
                self.found = true;
            }
            Expression::BuiltinCall {
                function: BuiltinFunction::Size | BuiltinFunction::Ndims,
                ..
            } if self.values_only => {}
            _ => self.walk_expression(expr),
        }
    }
}

impl FallibleExpressionRewriter for BindingEvaluator<'_> {
    // Substitute model occurrences only. The interpreter owns iterator scope,
    // range order, and values under these declaration identities.
    fn rewrite_expression(&mut self, expr: &Expression) -> Result<Expression, Self::Error> {
        let Expression::ArrayComprehension { indices, .. } = expr else {
            return self.walk_expression(expr);
        };
        let outer = self.comprehension_binders.len();
        self.comprehension_binders
            .extend(indices.iter().filter_map(|index| match index.binder {
                IndexBinderProvenance::Source(id) => Some(id),
                IndexBinderProvenance::Generated => None,
            }));
        let result = self.walk_expression(expr);
        self.comprehension_binders.truncate(outer);
        result
    }

    /// Close the arguments once per shared call (MLS §7.2.3). Keep the
    /// original entry for dependency walks and any fields that stay symbolic.
    fn rewrite_call_result(
        &mut self,
        id: CallResultId,
        span: Span,
    ) -> Result<Expression, Self::Error> {
        if let Some(closed) = self.functions.closed_calls.get(&id) {
            closed.as_ref().ok_or(())?;
        } else {
            let call = &self.flat.call_results.get(id).ok_or(())?.call;
            self.functions.closed_calls.to_mut().insert(id, None);
            let closed = self.rewrite_expression(call)?;
            self.functions
                .closed_calls
                .to_mut()
                .insert(id, Some(closed));
        }
        Ok(Expression::CallResult { id, span })
    }

    type Error = ();

    fn rewrite_var_ref_expression(
        &mut self,
        name: &Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Result<Expression, Self::Error> {
        // A declared enumeration literal is a constant of its type (MLS
        // §4.9.5), not a model variable: the interpreter reads it by name.
        let variable = name.instance_id().and_then(|id| self.variables.get(&id));
        let iterator = name.instance_id().is_none()
            && name
                .target_def_id()
                .is_some_and(|id| self.comprehension_binders.contains(&id));
        if variable.is_none()
            && subscripts.is_empty()
            && (iterator || self.functions.reference_enum(name).is_some())
        {
            return self.walk_var_ref_expression(name, subscripts, span);
        }
        let id = self.exact_variable(name).ok_or(())?;
        let value = self.reference_value(id, subscripts).ok_or(())?;
        self.functions.binding(&value, span, false).ok_or(())
    }
}

/// Model values are supplied only by exact, recursively proven substitutions.
/// Function locals and recursion remain owned by the constant interpreter.
struct FunctionInventory<'a> {
    flat: &'a flat::Model,
    translation: &'a TranslationInventory,
    // None marks an in-progress or unprovable call, as for binding values.
    closed_calls: Cow<'a, FxHashMap<CallResultId, Option<Expression>>>,
}

impl<'a> FunctionInventory<'a> {
    fn new(flat: &'a flat::Model, translation: &'a TranslationInventory) -> Self {
        Self {
            flat,
            translation,
            closed_calls: Cow::Owned(FxHashMap::default()),
        }
    }

    fn pure_value(&self, expression: &Expression) -> Option<Value> {
        self.eval_pure(expression).ok()
    }

    fn eval_pure(
        &self,
        expression: &Expression,
    ) -> Result<Value, rumoca_eval_flat::constant::EvalError> {
        let translation = self.translation.without_files();
        let inventory = FunctionInventory {
            flat: self.flat,
            translation: &translation,
            closed_calls: Cow::Borrowed(&self.closed_calls),
        };
        eval_expr(expression, &inventory)
    }

    fn binding(&self, value: &Value, span: Span, scalar: bool) -> Option<Expression> {
        if !is_foldable(value, scalar) {
            return None;
        }
        value.to_expression_with_enums(span, Some(self.translation))
    }
}

impl EvalEnvironment for FunctionInventory<'_> {
    fn call_result(&self, id: CallResultId) -> Option<&Expression> {
        match self.closed_calls.get(&id) {
            Some(closed) => closed.as_ref(),
            None => rumoca_core::CallResultTable::call_result(self.flat, id),
        }
    }

    fn get_value(&self, _name: &str) -> Option<Cow<'_, Value>> {
        None
    }

    fn get_function(&self, name: &str) -> Option<&Function> {
        self.flat
            .functions
            .values()
            .find(|function| function.name.as_str() == name)
    }

    fn resolved_function(&self, call: &Reference) -> Option<&Function> {
        let instance = call.resolved_function()?.instance_id;
        self.flat
            .functions
            .values()
            .find(|function| function.instance_id == Some(instance))
    }

    fn get_array_dimensions(&self, _name: &str) -> Option<&[i64]> {
        None
    }

    fn deferred_parameter(&self, _name: &str) -> Option<DeferredParameterSource> {
        None
    }

    fn translation(&self) -> Option<&TranslationInventory> {
        Some(self.translation)
    }
}
