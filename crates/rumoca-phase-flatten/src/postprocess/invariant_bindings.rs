//! Specialize fixed bindings after exact occurrence canonicalization.

use std::borrow::Cow;

use rumoca_core::resource_roots::ResourceRoots;
use rumoca_core::{
    BuiltinFunction, Expression, ExpressionRewriter, ExpressionVisitor, FallibleExpressionRewriter,
    Function, InstanceId, Literal, Reference, Span, Subscript, Variability,
};
use rumoca_eval_flat::constant::{DeferredParameterSource, EvalEnvironment, Value, eval_expr};
use rumoca_eval_flat::phase_constant::DeclaredEnumerationLiterals;
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

use crate::Context;

mod initial_algorithms;
use rustc_hash::FxHashMap;

/// Fold the invariant bindings SPEC_0040 FLAT-C01 proves into their values.
pub(crate) fn fold_invariant_bindings(
    flat: &mut flat::Model,
    ctx: &Context,
    tree: &ast::ClassTree,
) -> Result<(), crate::FlattenError> {
    let mut evaluator = BindingEvaluator::new(flat, ctx, tree);
    for variable in flat.variables.values() {
        evaluator.value(variable.instance_id);
    }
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
    let mut specialized = evaluator.specialized;
    let string_bound = evaluator.string_bound;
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
    let inventory = FunctionInventory::new(flat, ctx, tree);
    let decided = initial_algorithms::decide_string_initial_algorithms(flat, &inventory)?;
    initial_algorithms::apply(flat, decided);
    Ok(())
}

/// A fixed String operation inside a changeable binding can be closed without
/// substituting any of the other operands of its enclosing expression.
struct FixedStringOperations<'e, 'flat> {
    evaluator: &'e mut BindingEvaluator<'flat>,
    changed: bool,
}

impl ExpressionRewriter for FixedStringOperations<'_, '_> {
    fn rewrite_expression(&mut self, expr: &Expression) -> Expression {
        if matches!(expr, Expression::Binary { op, .. } if op.is_relational())
            && let Ok(closed) = self.evaluator.rewrite_expression(expr)
            && let Some(result) = super::constant_substituter::literal_string_relation(&closed)
        {
            self.changed = true;
            return result;
        }
        if let Expression::FunctionCall { name, .. } = expr
            && let Some(function) = self.evaluator.functions.resolved_function(name)
            && function.body_is_pure()
            // MLS §12.4.3: a call in expression position selects its first result.
            && matches!(function.outputs.as_slice(), [output, ..] if output.dimensions().is_empty())
            && self.evaluator.reads_string_value(expr)
            && let Ok(closed) = self.evaluator.rewrite_expression(expr)
            && let Ok(value) = eval_expr(&closed, &self.evaluator.functions)
            && let Some(result) = expr.span().and_then(|span| self.evaluator.functions.binding(&value, span, true))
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
    string_bound: rustc_hash::FxHashSet<InstanceId>,
}

impl<'a> BindingEvaluator<'a> {
    fn new(flat: &'a flat::Model, ctx: &'a Context, tree: &'a ast::ClassTree) -> Self {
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
            functions: FunctionInventory::new(flat, ctx, tree),
            values: FxHashMap::default(),
            specialized: FxHashMap::default(),
            string_bound: rustc_hash::FxHashSet::default(),
        }
    }

    fn value(&mut self, id: InstanceId) -> Option<Value> {
        if let Some(value) = self.values.get(&id) {
            return value.clone();
        }
        self.values.insert(id, None);
        let value = self.evaluate_binding(id);
        self.values.insert(id, value.clone());
        value
    }

    fn evaluate_binding(&mut self, id: InstanceId) -> Option<Value> {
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
        let string_bound = reads_string_value && !variable.evaluate;
        let invariant = match variable.variability {
            Variability::Constant(_) => true,
            Variability::Parameter(_) => {
                variable.evaluate || self.is_string(variable) || string_bound
            }
            _ => false,
        };
        if !invariant || variable.fixed_uniform() == Some(false) {
            return None;
        }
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
        let value = eval_expr(&closed, &self.functions).ok()?;
        let replacement =
            self.functions
                .binding(&value, binding.span()?, variable.dims.is_empty())?;
        self.specialized.insert(id, replacement);
        if string_bound {
            self.string_bound.insert(id);
        }
        Some(value)
    }

    fn specialize_strings(&mut self, expr: &Expression) -> Option<Expression> {
        let mut operations = FixedStringOperations {
            evaluator: self,
            changed: false,
        };
        let replacement = operations.rewrite_expression(expr);
        operations.changed.then_some(replacement)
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

    fn reads_string(&self, expression: &Expression) -> bool {
        let mut reads = StringReads {
            evaluator: self,
            values_only: false,
            found: false,
            calls: rumoca_core::CallResultWalk::new(self.flat),
        };
        reads.visit_expression(expression);
        reads.found
    }

    /// Whether an expression reads a String's value: a String read only for
    /// its shape (`size(substanceNames, 1)`) has a value Solve can evaluate.
    fn reads_string_value(&self, expression: &Expression) -> bool {
        let mut reads = StringReads {
            evaluator: self,
            values_only: true,
            found: false,
            calls: rumoca_core::CallResultWalk::new(self.flat),
        };
        reads.visit_expression(expression);
        reads.found
    }

    /// The value of a proven reference, selected by its literal subscripts.
    fn reference_value(&mut self, id: InstanceId, subscripts: &[Subscript]) -> Option<Value> {
        let mut value = self.value(id)?;
        for subscript in subscripts {
            let index = match subscript {
                Subscript::Index { value, .. } => *value,
                Subscript::Expr { expr, .. } => {
                    let expr = self.rewrite_expression(expr).ok()?;
                    eval_expr(&expr, &self.functions).ok()?.as_integer()?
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

impl ExpressionVisitor for StringReads<'_, '_> {
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }

    fn visit_expression(&mut self, expr: &Expression) {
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
            Expression::BuiltinCall {
                function: BuiltinFunction::Size | BuiltinFunction::Ndims,
                ..
            } if self.values_only => {}
            _ => self.walk_expression(expr),
        }
    }
}

impl FallibleExpressionRewriter for BindingEvaluator<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> Result<rumoca_core::Expression, Self::Error> {
        Ok(rumoca_core::Expression::CallResult { id, span })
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
        if variable.is_none()
            && subscripts.is_empty()
            && self.functions.reference_enum(name).is_some()
        {
            return self.walk_var_ref_expression(name, subscripts, span);
        }
        let id = name.instance_id().ok_or(())?;
        let variable = self.variables.get(&id).copied().flatten().ok_or(())?;
        let declaration = variable.component_ref.as_ref().ok_or(())?.target_def_id();
        if name.component_ref().ok_or(())?.target_def_id() != declaration {
            return Err(());
        }
        let value = self.reference_value(id, subscripts).ok_or(())?;
        self.functions.binding(&value, span, false).ok_or(())
    }
}

/// Model values are supplied only by exact, recursively proven substitutions.
/// Function locals and recursion remain owned by the constant interpreter.
struct FunctionInventory<'a> {
    flat: &'a flat::Model,
    resources: &'a ResourceRoots,
    enumeration_literals: &'a DeclaredEnumerationLiterals,
    declarations: &'a ast::AstIndexMap<String, rumoca_core::DefId>,
}

impl<'a> FunctionInventory<'a> {
    fn new(flat: &'a flat::Model, ctx: &'a Context, tree: &'a ast::ClassTree) -> Self {
        Self {
            flat,
            resources: &ctx.resource_roots,
            enumeration_literals: &ctx.declared_enumeration_literals,
            declarations: &tree.name_map,
        }
    }

    fn binding(&self, value: &Value, span: Span, scalar: bool) -> Option<Expression> {
        if !is_foldable(value, scalar) {
            return None;
        }
        value.to_expression_with_enums(span, &|kind, literal| {
            let def_id = *self.declarations.get(kind)?;
            let path = format!("{kind}.{literal}");
            let (declared, name) = self.get_enum(&path)?;
            if self.enumeration_type(def_id)? != kind || declared != kind || name != literal {
                return None;
            }
            let component = rumoca_core::ComponentReference::construct(
                false,
                span,
                vec![rumoca_core::ComponentRefPart {
                    ident: name.clone(),
                    span,
                    subs: Vec::new(),
                    def_id,
                }],
            )
            .ok()?;
            Some(Reference::with_component_reference(path, component))
        })
    }
}

impl EvalEnvironment for FunctionInventory<'_> {
    fn call_result(&self, id: rumoca_core::CallResultId) -> Option<&Expression> {
        rumoca_core::CallResultTable::call_result(self.flat, id)
    }

    fn get_value(&self, _name: &str) -> Option<Cow<'_, Value>> {
        None
    }

    fn get_enum(&self, name: &str) -> Option<&(String, String)> {
        self.enumeration_literals.literals.get(name)
    }

    fn enumeration_type(&self, declaration: rumoca_core::DefId) -> Option<&str> {
        self.enumeration_literals
            .types
            .get(&declaration)
            .map(String::as_str)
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

    fn predefined_types(&self) -> Option<flat::PredefinedTypeIds> {
        Some(self.flat.predefined_types)
    }

    fn translation_resources(&self) -> Option<&ResourceRoots> {
        Some(self.resources)
    }
}
