//! Compile-time constant evaluation for typecheck-time AST expressions.
//!
//! The typecheck phase needs early evaluation for:
//! - structural parameters and dimensions (MLS §10, §18)
//! - enum/integer/boolean conditions in guarded expressions
//! - shape inference before flattening produces Expression forms

mod declaration_dimensions;

pub use declaration_dimensions::DeclaredDimensions;

use crate::ast_scalar::{self, AstScalarContext};
use crate::function_control::FunctionStmtFlow;
use rumoca_core::{Causality, ClassType, OpBinary};
use rumoca_core::{
    Diagnostic as CommonDiagnostic, IntegerBinaryOperator, PrimaryLabel, Span,
    eval_integer_binary as eval_common_integer_binary, eval_integer_div_builtin,
};
#[cfg(test)]
use rumoca_ir_ast::TerminalType;
use rumoca_ir_ast::{ClassDef, Expression, Statement, StatementBlock, Subscript};
use rustc_hash::FxHashMap;
use std::borrow::Cow;
use std::cell::RefCell;
use std::collections::HashSet;
use std::sync::Arc;

pub use dimension_inference::{
    infer_dimensions_from_binding, infer_dimensions_from_binding_with_scope,
};

/// Typed lookup contract consumed by AST dimension inference.
///
/// The inference walk owns syntax once and borrows phase-local semantic facts
/// through this interface. Callers therefore do not need to clone their whole
/// constant environment into [`TypeCheckEvalContext`] for each expression.
pub trait DimensionInferenceContext {
    fn lookup_dimensions(&self, name: &str, scope: &str) -> Option<Vec<usize>>;
    fn scalar_value_known(&self, name: &str, scope: &str) -> bool;
    fn eval_integer(&self, expression: &Expression, scope: &str) -> Option<i64>;
    fn eval_real(&self, expression: &Expression, scope: &str) -> Option<f64>;
    fn eval_boolean(&self, expression: &Expression, scope: &str) -> Option<bool>;

    fn is_declared_scalar_reference(&self, _reference: &rumoca_ir_ast::ComponentReference) -> bool {
        false
    }

    /// Dimensions of the constant a resolved reference names, from that
    /// constant's own binding (MLS 5.3).
    fn declared_constant_dimensions(
        &self,
        _reference: &rumoca_ir_ast::ComponentReference,
        _scope: &str,
    ) -> Option<Vec<usize>> {
        None
    }

    fn infer_user_function_dimensions(
        &self,
        _function: &str,
        _arguments: &[Expression],
        _scope: &str,
    ) -> Option<Vec<usize>> {
        None
    }
}

/// Epsilon for compile-time real equality checks.
const REAL_COMPARISON_EPSILON: f64 = 1e-15;

/// Scope-aware lookup: resolve `scope.name` down to `name`.
///
/// For `scope=A.B.C`, this checks: `A.B.C.name`, `A.B.name`, `A.name`, `name`.
fn lookup_by_scope<'a, T>(name: &str, scope: &str, map: &'a FxHashMap<String, T>) -> Option<&'a T> {
    if scope.is_empty() {
        return map.get(name);
    }

    let mut qualified = String::with_capacity(scope.len() + 1 + name.len());
    let mut try_scope = |current_scope: &str| {
        qualified.clear();
        qualified.push_str(current_scope);
        qualified.push('.');
        qualified.push_str(name);
        map.get(qualified.as_str())
    };
    if let Some(val) = try_scope(scope) {
        return Some(val);
    }
    if let Some(val) =
        rumoca_core::find_map_top_level_splits_rev(scope, |base, _suffix| try_scope(base))
    {
        return Some(val);
    }

    map.get(name)
}

/// General lookup for constant/scalar evaluation.
fn lookup_with_scope<'a, T: PartialEq>(
    name: &str,
    scope: &str,
    map: &'a FxHashMap<String, T>,
) -> Option<&'a T> {
    lookup_by_scope(name, scope, map)
}

/// Structural lookup used by shape inference and strict dimension resolution.
fn lookup_structural_with_scope<'a, T: PartialEq>(
    name: &str,
    scope: &str,
    map: &'a FxHashMap<String, T>,
) -> Option<&'a T> {
    lookup_by_scope(name, scope, map)
}

fn component_reference_path(cr: &rumoca_ir_ast::ComponentReference) -> Cow<'_, str> {
    if cr.parts.len() == 1 {
        return Cow::Borrowed(cr.parts[0].ident.text.as_ref());
    }

    let mut path = String::new();
    for part in &cr.parts {
        if !path.is_empty() {
            path.push('.');
        }
        path.push_str(part.ident.text.as_ref());
    }
    Cow::Owned(path)
}

pub struct TypeCheckEvalContext {
    /// Cycle guard for dimension inference through constant bindings.
    dimension_walk: crate::declared_constants::ConstantWalk,
    pub integers: FxHashMap<String, i64>,
    pub reals: FxHashMap<String, f64>,
    pub booleans: FxHashMap<String, bool>,
    scalar_spans: FxHashMap<String, Span>,
    pub enums: FxHashMap<String, String>,
    pub dimensions: FxHashMap<String, Vec<usize>>,
    pub declared_dimensions: Arc<DeclaredDimensions>,
    /// Constant declarations by declaration identity (MLS 5.3).
    pub declared_constants: rumoca_ir_ast::DeclaredConstants,
    /// Function definitions for compile-time evaluation (MLS §12.4).
    pub functions: Arc<FxHashMap<String, ClassDef>>,
    /// The name in `functions` of each function, by its declaration. A call
    /// names its function by the declaration its reference resolved to, so a
    /// name written relative to an enclosing class (MLS §5.3) finds it.
    pub function_names: Arc<FxHashMap<rumoca_core::DefId, String>>,
    pub func_eval_depth: usize,
    pub enum_sizes: FxHashMap<String, usize>,
    pub enum_ordinals: FxHashMap<String, i64>,
    warning_keys: RefCell<HashSet<(String, Span)>>,
    warnings: RefCell<Vec<CommonDiagnostic>>,
}

impl Default for TypeCheckEvalContext {
    fn default() -> Self {
        Self::new()
    }
}

impl TypeCheckEvalContext {
    pub fn new() -> Self {
        Self {
            integers: FxHashMap::default(),
            reals: FxHashMap::default(),
            booleans: FxHashMap::default(),
            scalar_spans: FxHashMap::default(),
            enums: FxHashMap::default(),
            dimensions: FxHashMap::default(),
            declared_dimensions: Arc::default(),
            declared_constants: Default::default(),
            dimension_walk: Default::default(),
            functions: Arc::new(FxHashMap::default()),
            function_names: Arc::default(),
            func_eval_depth: 0,
            enum_sizes: FxHashMap::default(),
            enum_ordinals: FxHashMap::default(),
            warning_keys: RefCell::new(HashSet::default()),
            warnings: RefCell::new(Vec::new()),
        }
    }

    pub fn add_integer(&mut self, name: impl Into<String>, value: i64) {
        let name = name.into();
        self.integers.insert(name.clone(), value);
        self.scalar_spans.remove(&name);
    }

    pub fn add_real(&mut self, name: impl Into<String>, value: f64) {
        let name = name.into();
        self.reals.insert(name.clone(), value);
        self.scalar_spans.remove(&name);
    }

    fn remember_scalar_span(&mut self, name: &str, span: Span) {
        if !span.is_dummy() {
            self.scalar_spans.insert(name.to_string(), span);
        } else {
            self.scalar_spans.remove(name);
        }
    }

    fn scalar_span(&self, name: &str) -> Option<Span> {
        self.scalar_spans.get(name).copied()
    }

    pub fn add_dimensions(&mut self, name: impl Into<String>, dims: Vec<usize>) {
        self.dimensions.insert(name.into(), dims);
    }

    pub fn get_integer(&self, name: &str) -> Option<i64> {
        self.integers.get(name).copied()
    }

    pub fn get_dimensions(&self, name: &str) -> Option<&Vec<usize>> {
        self.dimensions.get(name)
    }

    pub fn emit_warning(&self, code: &str, message: impl Into<String>, span: Span, label: &str) {
        let key = (code.to_string(), span);
        if !self.warning_keys.borrow_mut().insert(key) {
            return;
        }
        let message = message.into();
        let diagnostic = if span.is_dummy() {
            CommonDiagnostic::global_warning(code, message)
        } else {
            CommonDiagnostic::warning(code, message, PrimaryLabel::new(span).with_message(label))
        };
        self.warnings.borrow_mut().push(diagnostic);
    }

    pub fn take_warnings(&self) -> Vec<CommonDiagnostic> {
        std::mem::take(&mut *self.warnings.borrow_mut())
    }
}

impl DimensionInferenceContext for TypeCheckEvalContext {
    fn declared_constant_dimensions(
        &self,
        reference: &rumoca_ir_ast::ComponentReference,
        scope: &str,
    ) -> Option<Vec<usize>> {
        self.dimension_walk
            .enter(&self.declared_constants, reference, |binding| {
                infer_dimensions_from_binding_with_scope(binding, self, scope)
            })
    }

    fn is_declared_scalar_reference(&self, reference: &rumoca_ir_ast::ComponentReference) -> bool {
        self.declared_dimensions.proves_scalar_reference(reference)
    }

    fn lookup_dimensions(&self, name: &str, scope: &str) -> Option<Vec<usize>> {
        lookup_structural_with_scope(name, scope, &self.dimensions).cloned()
    }

    fn scalar_value_known(&self, name: &str, scope: &str) -> bool {
        lookup_with_scope(name, scope, &self.integers).is_some()
            || lookup_with_scope(name, scope, &self.reals).is_some()
            || lookup_with_scope(name, scope, &self.booleans).is_some()
            || lookup_with_scope(name, scope, &self.enums).is_some()
            || lookup_with_scope(name, scope, &self.enum_ordinals).is_some()
    }

    fn eval_integer(&self, expression: &Expression, scope: &str) -> Option<i64> {
        eval_integer_with_scope(expression, self, scope)
    }

    fn eval_real(&self, expression: &Expression, scope: &str) -> Option<f64> {
        eval_real_with_scope(expression, self, scope)
    }

    fn eval_boolean(&self, expression: &Expression, scope: &str) -> Option<bool> {
        eval_boolean_with_scope(expression, self, scope)
    }

    fn infer_user_function_dimensions(
        &self,
        function: &str,
        arguments: &[Expression],
        scope: &str,
    ) -> Option<Vec<usize>> {
        infer_dims_from_user_func(function, arguments, self, scope)
    }
}

const WT006_INVALID_INT_COERCION: &str = "WT006";
const WT007_INT_FOLD_OVERFLOW: &str = "WT007";

fn checked_real_to_i64(
    value: f64,
    ctx: &TypeCheckEvalContext,
    span: Span,
    context: &str,
) -> Option<i64> {
    if !value.is_finite() {
        ctx.emit_warning(
            WT006_INVALID_INT_COERCION,
            format!(
                "non-finite real value {value} cannot be used as a compile-time integer while evaluating {context}; skipping constant fold"
            ),
            span,
            "invalid compile-time integer coercion",
        );
        return None;
    }
    if value < i64::MIN as f64 || value > i64::MAX as f64 {
        ctx.emit_warning(
            WT006_INVALID_INT_COERCION,
            format!(
                "real value {value} is outside i64 range while evaluating {context}; skipping constant fold"
            ),
            span,
            "out-of-range compile-time integer coercion",
        );
        return None;
    }
    Some(value as i64)
}

fn checked_integral_real_to_i64(
    value: f64,
    ctx: &TypeCheckEvalContext,
    span: Span,
    context: &str,
) -> Option<i64> {
    let rounded = value.round();
    ((value - rounded).abs() < REAL_COMPARISON_EPSILON)
        .then_some(rounded)
        .and_then(|integral| checked_real_to_i64(integral, ctx, span, context))
}

fn emit_integer_overflow_warning(ctx: &TypeCheckEvalContext, span: Span, context: &str) {
    ctx.emit_warning(
        WT007_INT_FOLD_OVERFLOW,
        format!("compile-time integer overflow while evaluating {context}; skipping constant fold"),
        span,
        "integer overflow during constant evaluation",
    );
}

fn checked_abs_with_warning(
    value: i64,
    ctx: &TypeCheckEvalContext,
    span: Span,
    context: &str,
) -> Option<i64> {
    let result = value.checked_abs();
    if result.is_none() {
        emit_integer_overflow_warning(ctx, span, context);
    }
    result
}

fn try_fold_integers_with_warning<I>(
    values: I,
    init: i64,
    ctx: &TypeCheckEvalContext,
    span: Span,
    context: &str,
    combine: impl Fn(i64, i64) -> Option<i64>,
) -> Option<i64>
where
    I: IntoIterator<Item = i64>,
{
    values.into_iter().try_fold(init, |acc, value| {
        let result = combine(acc, value);
        if result.is_none() {
            emit_integer_overflow_warning(ctx, span, context);
        }
        result
    })
}

fn eval_integer_binary_with_warning(
    op: &OpBinary,
    lhs: i64,
    rhs: i64,
    ctx: &TypeCheckEvalContext,
    span: Span,
) -> Option<i64> {
    let operator = match op {
        OpBinary::Add | OpBinary::AddElem => IntegerBinaryOperator::Add,
        OpBinary::Sub | OpBinary::SubElem => IntegerBinaryOperator::Sub,
        OpBinary::Mul | OpBinary::MulElem => IntegerBinaryOperator::Mul,
        OpBinary::Div | OpBinary::DivElem => IntegerBinaryOperator::Div,
        OpBinary::Exp | OpBinary::ExpElem => IntegerBinaryOperator::Exp,
        _ => return None,
    };
    let value = eval_common_integer_binary(operator, lhs, rhs);
    if value.is_none()
        && matches!(
            operator,
            IntegerBinaryOperator::Add
                | IntegerBinaryOperator::Sub
                | IntegerBinaryOperator::Mul
                | IntegerBinaryOperator::Exp
        )
    {
        ctx.emit_warning(
            WT007_INT_FOLD_OVERFLOW,
            format!(
                "compile-time integer overflow while evaluating {lhs} {op:?} {rhs}; skipping constant fold"
            ),
            span,
            "integer overflow during constant evaluation",
        );
    }
    value
}

/// Scope-aware evaluation for integer builtins and pure functions.
fn eval_integer_func_with_scope(
    func_name: &str,
    args: &[Expression],
    ctx: &TypeCheckEvalContext,
    scope: &str,
    call_span: Span,
) -> Option<i64> {
    if let Some(value) =
        eval_builtin_integer_func_with_scope(func_name, args, ctx, scope, call_span)
    {
        return Some(value);
    }

    eval_user_func_integer(func_name, args, ctx, scope)
}

fn eval_builtin_integer_func_with_scope(
    func_name: &str,
    args: &[Expression],
    ctx: &TypeCheckEvalContext,
    scope: &str,
    call_span: Span,
) -> Option<i64> {
    match func_name {
        "integer" if args.len() == 1 => eval_real_with_scope(&args[0], ctx, scope)
            .and_then(|r| {
                checked_real_to_i64(
                    rumoca_core::modelica_integer_value(r),
                    ctx,
                    call_span,
                    "integer(...)",
                )
            })
            .or_else(|| eval_integer_with_scope(&args[0], ctx, scope)),
        "size" if args.len() == 2 => eval_integer_size_with_scope(&args[0], &args[1], ctx, scope),
        "abs" if args.len() == 1 => eval_integer_with_scope(&args[0], ctx, scope)
            .and_then(|value| checked_abs_with_warning(value, ctx, call_span, "abs(...)")),
        "max" if args.len() == 2 => {
            let a = eval_integer_with_scope(&args[0], ctx, scope)?;
            let b = eval_integer_with_scope(&args[1], ctx, scope)?;
            Some(a.max(b))
        }
        "max" if args.len() == 1 => {
            // max(array) reduction form - returns maximum element
            eval_integer_array_with_scope(&args[0], ctx, scope)
                .and_then(|vals| vals.into_iter().max())
        }
        "min" if args.len() == 2 => {
            let a = eval_integer_with_scope(&args[0], ctx, scope)?;
            let b = eval_integer_with_scope(&args[1], ctx, scope)?;
            Some(a.min(b))
        }
        "min" if args.len() == 1 => {
            // min(array) reduction form - returns minimum element
            eval_integer_array_with_scope(&args[0], ctx, scope)
                .and_then(|vals| vals.into_iter().min())
        }
        "div" if args.len() == 2 => {
            let a = eval_integer_with_scope(&args[0], ctx, scope)?;
            let b = eval_integer_with_scope(&args[1], ctx, scope)?;
            eval_integer_div_builtin(a, b)
        }
        "mod" if args.len() == 2 => {
            let a = eval_integer_with_scope(&args[0], ctx, scope)?;
            let b = eval_integer_with_scope(&args[1], ctx, scope)?;
            rumoca_core::eval_integer_mod_builtin(a, b)
        }
        "floor" if args.len() == 1 => eval_real_with_scope(&args[0], ctx, scope)
            .and_then(|r| checked_real_to_i64(r.floor(), ctx, call_span, "floor(...)")),
        "ceil" if args.len() == 1 => eval_real_with_scope(&args[0], ctx, scope)
            .and_then(|r| checked_real_to_i64(r.ceil(), ctx, call_span, "ceil(...)")),
        "sum" if args.len() == 1 => {
            eval_integer_array_with_scope(&args[0], ctx, scope).and_then(|vals| {
                try_fold_integers_with_warning(
                    vals,
                    0_i64,
                    ctx,
                    call_span,
                    "sum(...)",
                    i64::checked_add,
                )
            })
        }
        "product" if args.len() == 1 => eval_integer_array_with_scope(&args[0], ctx, scope)
            .and_then(|vals| {
                try_fold_integers_with_warning(
                    vals,
                    1_i64,
                    ctx,
                    call_span,
                    "product(...)",
                    i64::checked_mul,
                )
            }),
        "rem" if args.len() == 2 => {
            let a = eval_integer_with_scope(&args[0], ctx, scope)?;
            let b = eval_integer_with_scope(&args[1], ctx, scope)?;
            rumoca_core::eval_integer_rem_builtin(a, b)
        }
        "sign" if args.len() == 1 => {
            eval_integer_with_scope(&args[0], ctx, scope).map(|v| v.signum())
        }
        "ndims" if args.len() == 1 => {
            if let Some(array_name) = extract_component_path(&args[0])
                && let Some(dims) = lookup_dims_with_scope(&array_name, ctx, scope)
            {
                return Some(dims.len() as i64);
            }
            // Fallback: infer dimensions from expression
            infer_dimensions_from_binding_with_scope(&args[0], ctx, scope)
                .map(|dims| dims.len() as i64)
        }
        _ => None,
    }
}

fn eval_integer_size_with_scope(
    array: &Expression,
    dimension: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<i64> {
    let dimension = eval_integer_with_scope(dimension, ctx, scope)? as usize;
    if dimension < 1 {
        return None;
    }
    // Prefer the declared shape, then infer constructors and array literals.
    if let Some(array_name) = extract_component_path(array)
        && let Some(dimensions) = lookup_dims_with_scope(&array_name, ctx, scope)
        && let Some(value) = dimensions.get(dimension - 1)
    {
        return Some(*value as i64);
    }
    infer_dimensions_from_binding_with_scope(array, ctx, scope)?
        .get(dimension - 1)
        .map(|value| *value as i64)
}

const MAX_FUNC_EVAL_DEPTH: usize = 10;

/// The name a called function is evaluated under: the name of the declaration
/// its reference resolved to, and its spelling where it resolved to none (a
/// builtin).
fn called_function_name<'a>(
    function: &'a rumoca_ir_ast::ComponentReference,
    ctx: &'a TypeCheckEvalContext,
) -> Cow<'a, str> {
    function
        .target_def_id()
        .and_then(|declaration| ctx.function_names.get(&declaration))
        .map_or_else(
            || component_reference_path(function),
            |name| Cow::Borrowed(name.as_str()),
        )
}

fn lookup_function<'a>(func_name: &str, ctx: &'a TypeCheckEvalContext) -> Option<&'a ClassDef> {
    ctx.functions.get(func_name)
}

fn find_func_output_name(func_def: &ClassDef) -> Option<String> {
    func_def
        .components
        .iter()
        .find(|(_, comp)| matches!(comp.causality, Causality::Output(_)))
        .map(|(name, _)| name.clone())
}

fn integral_real_to_i64(
    value: f64,
    ctx: &TypeCheckEvalContext,
    span: Span,
    context: &str,
) -> Option<i64> {
    checked_integral_real_to_i64(value, ctx, span, context)
}

fn local_has_scalar(local: &TypeCheckEvalContext, name: &str) -> bool {
    local.integers.contains_key(name)
        || local.reals.contains_key(name)
        || local.booleans.contains_key(name)
}

fn bind_local_scalar_value(
    local: &mut TypeCheckEvalContext,
    name: &str,
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) {
    if let Some(v) = eval_integer_with_scope(expr, ctx, scope) {
        local.integers.insert(name.to_string(), v);
        local.reals.insert(name.to_string(), v as f64);
        local.remember_scalar_span(name, expr.span());
        return;
    }
    if let Some(v) = eval_real_with_scope(expr, ctx, scope) {
        local.reals.insert(name.to_string(), v);
        local.remember_scalar_span(name, expr.span());
        if let Some(i) = integral_real_to_i64(v, ctx, expr.span(), "local scalar binding") {
            local.integers.insert(name.to_string(), i);
        }
        return;
    }
    if let Some(v) = eval_boolean_with_scope(expr, ctx, scope) {
        local.booleans.insert(name.to_string(), v);
        local.scalar_spans.remove(name);
    }
}

/// Build a local evaluation context for interpreting a function call (MLS §12.4).
///
/// Maps formal input parameters to actual argument values. Falls back to
/// default values when arguments are not provided.
fn build_func_eval_context(
    func_def: &ClassDef,
    args: &[Expression],
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<TypeCheckEvalContext> {
    let mut local = TypeCheckEvalContext::new();
    local.functions = Arc::clone(&ctx.functions);
    local.function_names = Arc::clone(&ctx.function_names);
    local.declared_dimensions = Arc::clone(&ctx.declared_dimensions);
    local.func_eval_depth = ctx.func_eval_depth + 1;
    if local.func_eval_depth > MAX_FUNC_EVAL_DEPTH {
        return None;
    }
    let inputs: Vec<_> = func_def
        .components
        .iter()
        .filter(|(_, comp)| matches!(comp.causality, Causality::Input(_)))
        .collect();
    // Pass 1: match positional (non-named) arguments
    let mut positional_idx = 0;
    for arg in args {
        if matches!(arg, Expression::NamedArgument { .. }) {
            continue; // Named args handled in pass 2
        }
        if positional_idx < inputs.len() {
            let (param_name, _) = &inputs[positional_idx];
            bind_local_scalar_value(&mut local, param_name, arg, ctx, scope);
        }
        positional_idx += 1;
    }
    // Pass 2: match named arguments by name
    for arg in args {
        if let Expression::NamedArgument { name, value, .. } = arg
            && let Some((param_name, _)) = inputs
                .iter()
                .find(|(n, _)| n.as_str() == name.text.as_ref())
        {
            bind_local_scalar_value(&mut local, param_name, value, ctx, scope);
        }
    }
    // Pass 3: fill remaining inputs from their declaration binding (MLS §12.4.1:
    // an input not supplied by the call takes its default from the declaration).
    //
    // The `start` attribute is not a default argument. MLS §4.9 makes it an
    // initial guess and the parser seeds it with the declared type's default, so
    // reading it would hand an unsupplied input a value the function never
    // declared (SPEC_0008). An input left unbound simply stays absent, and the
    // fold that needs it declines.
    for (param_name, param_comp) in &inputs {
        if local_has_scalar(&local, param_name) {
            continue;
        }
        if let Some(binding) = &param_comp.binding {
            bind_local_scalar_value(&mut local, param_name, binding, ctx, scope);
        }
    }
    Some(local)
}

/// Try to evaluate a user-defined pure function returning a scalar integer (MLS §12.4).
///
/// Looks up the function definition, builds a local context with input values,
/// interprets the algorithm section, and returns the output variable's value.
fn eval_user_func_integer(
    func_name: &str,
    args: &[Expression],
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<i64> {
    if ctx.func_eval_depth >= MAX_FUNC_EVAL_DEPTH {
        return None;
    }
    let func_def = lookup_function(func_name, ctx)?;
    if func_def.class_type != ClassType::Function {
        return None;
    }
    let mut local_ctx = build_func_eval_context(func_def, args, ctx, scope)?;
    let output_name = find_func_output_name(func_def)?;
    for algo in &func_def.algorithms {
        if matches!(
            interpret_stmts(algo, &mut local_ctx)?,
            FunctionStmtFlow::Return
        ) {
            break;
        }
    }
    local_ctx.integers.get(&output_name).copied().or_else(|| {
        let span = local_ctx.scalar_span(&output_name)?;
        local_ctx
            .reals
            .get(&output_name)
            .and_then(|v| integral_real_to_i64(*v, &local_ctx, span, "function return"))
    })
}

/// Interpret a sequence of algorithm statements (MLS §11.1).
fn interpret_stmts(
    stmts: &[Statement],
    ctx: &mut TypeCheckEvalContext,
) -> Option<FunctionStmtFlow> {
    for stmt in stmts {
        let flow = interpret_stmt(stmt, ctx)?;
        if flow != FunctionStmtFlow::Continue {
            return Some(flow);
        }
    }
    Some(FunctionStmtFlow::Continue)
}

/// Interpret a single algorithm statement for compile-time function evaluation.
///
/// Handles assignment and if-elseif-else branching. Returns None if the
/// statement cannot be interpreted (unsupported construct or evaluation failure).
fn interpret_stmt(stmt: &Statement, ctx: &mut TypeCheckEvalContext) -> Option<FunctionStmtFlow> {
    match stmt {
        Statement::Assignment { comp, value } => {
            let var_name = comp.to_string();
            if let Some(val) = eval_integer_with_scope(value, ctx, "") {
                ctx.integers.insert(var_name.clone(), val);
                ctx.reals.insert(var_name.clone(), val as f64);
                ctx.remember_scalar_span(&var_name, value.span());
                return Some(FunctionStmtFlow::Continue);
            }
            if let Some(val) = eval_real_with_scope(value, ctx, "") {
                ctx.reals.insert(var_name.clone(), val);
                ctx.remember_scalar_span(&var_name, value.span());
                if let Some(i) =
                    integral_real_to_i64(val, ctx, value.span(), "algorithm assignment")
                {
                    ctx.integers.insert(var_name, i);
                }
                return Some(FunctionStmtFlow::Continue);
            }
            if let Some(val) = eval_boolean_with_scope(value, ctx, "") {
                ctx.booleans.insert(var_name.clone(), val);
                ctx.scalar_spans.remove(&var_name);
            }
            Some(FunctionStmtFlow::Continue)
        }
        Statement::If {
            cond_blocks,
            else_block,
        } => interpret_if_stmt(cond_blocks, else_block.as_deref(), ctx),
        Statement::For { indices, equations } => interpret_for_stmt(indices, equations, ctx),
        Statement::While(block) => interpret_while_stmt(block, ctx),
        Statement::Break { .. } => Some(FunctionStmtFlow::Break),
        Statement::Return { .. } => Some(FunctionStmtFlow::Return),
        Statement::Empty => Some(FunctionStmtFlow::Continue),
        Statement::Assert { condition, .. } => interpret_assertion(condition, ctx),
        Statement::FunctionCall {
            comp,
            args,
            outputs,
        } if outputs.is_empty() && comp.to_string() == "assert" => {
            interpret_assertion(args.first()?, ctx)
        }
        _ => None,
    }
}

/// An assertion whose condition holds lets the evaluation continue (MLS
/// §8.3.7). One that fails, or whose condition has no translation-time value,
/// declines the fold, so the call stays in the model and reports there.
fn interpret_assertion(
    condition: &Expression,
    ctx: &TypeCheckEvalContext,
) -> Option<FunctionStmtFlow> {
    eval_boolean_with_scope(condition, ctx, "")
        .filter(|holds| *holds)
        .map(|_| FunctionStmtFlow::Continue)
}

/// Interpret an if-elseif-else statement (MLS §11.2.6).
fn interpret_if_stmt(
    cond_blocks: &[StatementBlock],
    else_block: Option<&[Statement]>,
    ctx: &mut TypeCheckEvalContext,
) -> Option<FunctionStmtFlow> {
    for block in cond_blocks {
        match eval_boolean_with_scope(&block.cond, ctx, "") {
            Some(true) => return interpret_stmts(&block.stmts, ctx),
            Some(false) => continue,
            None => return None,
        }
    }
    if let Some(else_stmts) = else_block {
        interpret_stmts(else_stmts, ctx)
    } else {
        Some(FunctionStmtFlow::Continue)
    }
}

/// Interpret a for-loop statement (MLS §11.2.4).
fn interpret_for_stmt(
    indices: &[rumoca_ir_ast::ForIndex],
    equations: &[Statement],
    ctx: &mut TypeCheckEvalContext,
) -> Option<FunctionStmtFlow> {
    if indices.len() != 1 {
        return None;
    }
    let idx = &indices[0];
    let var_name = idx.ident.text.to_string();
    let (start, end) = eval_for_range(&idx.range, ctx)?;
    for i in start..=end {
        ctx.integers.insert(var_name.clone(), i);
        match interpret_stmts(equations, ctx)? {
            FunctionStmtFlow::Continue => {}
            FunctionStmtFlow::Break => {
                ctx.integers.remove(&var_name);
                ctx.scalar_spans.remove(&var_name);
                return Some(FunctionStmtFlow::Continue);
            }
            FunctionStmtFlow::Return => {
                ctx.integers.remove(&var_name);
                ctx.scalar_spans.remove(&var_name);
                return Some(FunctionStmtFlow::Return);
            }
        }
    }
    ctx.integers.remove(&var_name);
    ctx.scalar_spans.remove(&var_name);
    Some(FunctionStmtFlow::Continue)
}

/// Interpret a while-loop statement (MLS §11.2.5).
fn interpret_while_stmt(
    block: &StatementBlock,
    ctx: &mut TypeCheckEvalContext,
) -> Option<FunctionStmtFlow> {
    const MAX_WHILE_ITERATIONS: usize = 100_000;
    for _ in 0..MAX_WHILE_ITERATIONS {
        match eval_boolean_with_scope(&block.cond, ctx, "") {
            Some(true) => match interpret_stmts(&block.stmts, ctx)? {
                FunctionStmtFlow::Continue => {}
                FunctionStmtFlow::Break => return Some(FunctionStmtFlow::Continue),
                FunctionStmtFlow::Return => return Some(FunctionStmtFlow::Return),
            },
            Some(false) => return Some(FunctionStmtFlow::Continue),
            None => return None,
        }
    }
    None
}

/// Evaluate a for-loop range expression to (start, end) bounds.
fn eval_for_range(range: &Expression, ctx: &TypeCheckEvalContext) -> Option<(i64, i64)> {
    if let Expression::Range { start, end, .. } = range {
        let s = eval_integer_with_scope(start, ctx, "")?;
        let e = eval_integer_with_scope(end, ctx, "")?;
        Some((s, e))
    } else {
        None
    }
}

/// Look up array dimensions with scope-aware progressive lookup.
///
/// For `array_name` = "a" and `scope` = "tf.inner", tries:
/// 1. "tf.inner.a"
/// 2. "tf.a"
/// 3. "a"
fn lookup_dims_with_scope<'a>(
    array_name: &str,
    ctx: &'a TypeCheckEvalContext,
    scope: &str,
) -> Option<&'a Vec<usize>> {
    lookup_with_scope(array_name, scope, &ctx.dimensions)
}

/// Flatten a matrix row element into integer values.
fn flatten_matrix_row(
    elem: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
    result: &mut Vec<i64>,
) -> Option<()> {
    if let Expression::Array { elements: row, .. } = elem {
        for sub in row {
            result.push(eval_integer_with_scope(sub, ctx, scope)?);
        }
    } else {
        result.push(eval_integer_with_scope(elem, ctx, scope)?);
    }
    Some(())
}

/// Try to evaluate an array expression to a Vec of integers (for sum/product/max/min).
///
/// Handles both flat arrays `{1, 2, 3}` and matrix syntax `[a; b; c]` where
/// each element may be a single-element row array.
fn eval_integer_array_with_scope(
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<Vec<i64>> {
    match expr {
        Expression::Array { elements, kind, .. } if kind.concatenation_axis().is_some() => {
            // Matrix syntax [a; b; c] - flatten row arrays to scalar elements
            let mut result = Vec::new();
            for elem in elements {
                flatten_matrix_row(elem, ctx, scope, &mut result)?;
            }
            Some(result)
        }
        Expression::Array { elements, .. } => {
            // Flat array {a, b, c}
            elements
                .iter()
                .map(|e| eval_integer_with_scope(e, ctx, scope))
                .collect()
        }
        Expression::Parenthesized { inner, .. } => eval_integer_array_with_scope(inner, ctx, scope),
        _ => None,
    }
}

struct TypeCheckScalarAdapter<'a> {
    ctx: &'a TypeCheckEvalContext,
    walk: crate::declared_constants::ConstantWalk,
}

impl<'a> TypeCheckScalarAdapter<'a> {
    fn new(ctx: &'a TypeCheckEvalContext) -> Self {
        Self {
            ctx,
            walk: Default::default(),
        }
    }

    /// Evaluate the constant a resolved reference names in that constant's own
    /// lexical scope (MLS 5.3), whichever scope reads it.
    fn declared_constant<T>(
        &self,
        expr: &Expression,
        eval: impl FnOnce(&Expression) -> Option<T>,
    ) -> Option<T> {
        let Expression::ComponentReference(reference) = expr else {
            return None;
        };
        self.walk
            .enter(&self.ctx.declared_constants, reference, eval)
    }
}
impl AstScalarContext for TypeCheckScalarAdapter<'_> {
    fn lookup_integer(&self, expr: &Expression, scope: &str, depth: usize) -> Option<i64> {
        let path = rumoca_ir_ast::expression_component_path(expr)?.to_flat_string();
        lookup_with_scope(&path, scope, &self.ctx.integers)
            .copied()
            .or_else(|| lookup_with_scope(&path, scope, &self.ctx.enum_ordinals).copied())
            .or_else(|| {
                self.declared_constant(expr, |binding| {
                    ast_scalar::eval_integer(binding, self, scope, depth + 1)
                })
            })
    }

    fn lookup_real(&self, expr: &Expression, scope: &str, depth: usize) -> Option<f64> {
        let path = rumoca_ir_ast::expression_component_path(expr)?.to_flat_string();
        lookup_by_scope(&path, scope, &self.ctx.reals)
            .copied()
            .or_else(|| {
                lookup_by_scope(&path, scope, &self.ctx.integers).map(|value| *value as f64)
            })
            .or_else(|| {
                self.declared_constant(expr, |binding| {
                    ast_scalar::eval_real(binding, self, scope, depth + 1)
                })
            })
    }

    fn lookup_boolean(&self, expr: &Expression, scope: &str, depth: usize) -> Option<bool> {
        let path = rumoca_ir_ast::expression_component_path(expr)?.to_flat_string();
        lookup_boolean_with_scope(&path, self.ctx, scope).or_else(|| {
            self.declared_constant(expr, |binding| {
                ast_scalar::eval_boolean(binding, self, scope, depth + 1)
            })
        })
    }

    fn call_integer(
        &self,
        function: &rumoca_ir_ast::ComponentReference,
        args: &[Expression],
        scope: &str,
        _depth: usize,
        span: Span,
    ) -> Option<i64> {
        let function = called_function_name(function, self.ctx);
        eval_integer_func_with_scope(&function, args, self.ctx, scope, span)
    }

    fn call_real(
        &self,
        function: &rumoca_ir_ast::ComponentReference,
        args: &[Expression],
        scope: &str,
        _depth: usize,
        _span: Span,
    ) -> Option<f64> {
        let function = called_function_name(function, self.ctx);
        eval_real_func_with_scope(&function, args, self.ctx, scope)
    }

    fn enum_equal(
        &self,
        lhs: &Expression,
        rhs: &Expression,
        scope: &str,
        _depth: usize,
    ) -> Option<bool> {
        eval_enum_comparison(lhs, rhs, self.ctx, scope)
    }

    fn coerce_integral_real(&self, value: f64, span: Span) -> Option<i64> {
        checked_real_to_i64(value, self.ctx, span, "real literal")
    }

    fn integer_binary(&self, op: &OpBinary, lhs: i64, rhs: i64, span: Span) -> Option<i64> {
        eval_integer_binary_with_warning(op, lhs, rhs, self.ctx, span)
    }

    fn negate_integer(&self, value: i64, span: Span) -> Option<i64> {
        let value = value.checked_neg();
        if value.is_none() {
            self.ctx.emit_warning(
                WT007_INT_FOLD_OVERFLOW,
                "compile-time integer overflow while evaluating unary minus; skipping constant fold",
                span,
                "integer overflow during constant evaluation",
            );
        }
        value
    }
}

/// Try to evaluate an AST expression to an integer.
pub fn eval_integer(expr: &Expression, ctx: &TypeCheckEvalContext) -> Option<i64> {
    eval_integer_with_scope(expr, ctx, "")
}

/// Try to evaluate an AST expression to a real.
pub fn eval_real(expr: &Expression, ctx: &TypeCheckEvalContext) -> Option<f64> {
    eval_real_with_scope(expr, ctx, "")
}

/// Try to evaluate an AST expression to a real with scope-aware lookup.
pub fn eval_real_with_scope(
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<f64> {
    ast_scalar::eval_real(expr, &TypeCheckScalarAdapter::new(ctx), scope, 0)
}

/// Scope-aware evaluation of real-valued function calls.
fn eval_real_func_with_scope(
    func_name: &str,
    args: &[Expression],
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<f64> {
    if let [arg] = args
        && let Some(function) = rumoca_core::BuiltinFunction::from_name(func_name)
        && crate::real_domain::RealDomain::of(function).is_some()
    {
        return crate::real_domain::fold_unary(function, eval_real_with_scope(arg, ctx, scope)?);
    }
    match func_name {
        "abs" if args.len() == 1 => eval_real_with_scope(&args[0], ctx, scope).map(|v| v.abs()),
        "floor" if args.len() == 1 => eval_real_with_scope(&args[0], ctx, scope).map(|v| v.floor()),
        "ceil" if args.len() == 1 => eval_real_with_scope(&args[0], ctx, scope).map(|v| v.ceil()),
        "max" if args.len() == 2 => {
            let a = eval_real_with_scope(&args[0], ctx, scope)?;
            let b = eval_real_with_scope(&args[1], ctx, scope)?;
            Some(a.max(b))
        }
        "min" if args.len() == 2 => {
            let a = eval_real_with_scope(&args[0], ctx, scope)?;
            let b = eval_real_with_scope(&args[1], ctx, scope)?;
            Some(a.min(b))
        }
        _ => None,
    }
}

/// Look up a boolean value with scope-aware progressive lookup.
fn lookup_boolean_with_scope(
    ref_path: &str,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<bool> {
    lookup_with_scope(ref_path, scope, &ctx.booleans).copied()
}

/// Try to evaluate a boolean expression with scope-aware lookup.
pub fn eval_boolean_with_scope(
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<bool> {
    ast_scalar::eval_boolean(expr, &TypeCheckScalarAdapter::new(ctx), scope, 0)
}

/// Try to evaluate an AST expression to a boolean.
pub fn eval_boolean(expr: &Expression, ctx: &TypeCheckEvalContext) -> Option<bool> {
    eval_boolean_with_scope(expr, ctx, "")
}

/// Extract a component path from an expression (for size() calls).
fn extract_component_path(expr: &Expression) -> Option<String> {
    rumoca_ir_ast::expression_component_path(expr).map(|path| path.to_flat_string())
}

/// Evaluate an enumeration-valued expression using scope-aware parameter lookup.
pub fn eval_enum_with_scope(
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<String> {
    get_enum_expr_value(expr, ctx, scope)
}

/// Look up an enumeration value with scope-aware progressive lookup.
///
/// For `ref_path` = "filterType" and `scope` = "CDF", tries:
/// 1. "CDF.filterType"
/// 2. "filterType"
fn lookup_enum_with_scope<'a>(
    ref_path: &str,
    ctx: &'a TypeCheckEvalContext,
    scope: &str,
) -> Option<&'a str> {
    lookup_with_scope(ref_path, scope, &ctx.enums).map(|s| s.as_str())
}

/// Compare two enumeration values using suffix matching.
///
/// Enum values may be stored with different qualification levels:
/// - "CriticalDamping" vs "AnalogFilter.CriticalDamping" vs "Modelica.Blocks.Types.AnalogFilter.CriticalDamping"
///
/// Suffix matching ensures these all compare as equal.
fn enum_values_equal(a: &str, b: &str) -> bool {
    rumoca_core::enum_values_equal(a, b)
}

/// Try to evaluate an enumeration comparison expression.
///
/// Handles patterns like:
/// - `filterType == Modelica.Blocks.Types.FilterType.LowPass`
/// - `analogFilter == AnalogFilter.CriticalDamping`
fn eval_enum_comparison(
    lhs: &Expression,
    rhs: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<bool> {
    // Get enum value for LHS: either direct literal or looked up from variable
    let lhs_val = get_enum_expr_value(lhs, ctx, scope)?;
    let rhs_val = get_enum_expr_value(rhs, ctx, scope)?;
    Some(enum_values_equal(&lhs_val, &rhs_val))
}

/// Get the enumeration value for an expression (either a literal or a variable reference).
fn get_enum_expr_value(
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<String> {
    match expr {
        Expression::ComponentReference(cr) if !cr.parts.is_empty() => {
            let path = cr
                .parts
                .iter()
                .map(|p| p.ident.text.as_ref())
                .collect::<Vec<_>>()
                .join(".");

            // If it looks like a qualified enum literal (has dots and no subscripts)
            if cr.parts.len() >= 2 && cr.parts.iter().all(|p| p.subs.is_none()) {
                // First try as a variable reference that holds an enum value
                if let Some(val) = lookup_enum_with_scope(&path, ctx, scope) {
                    return Some(val.to_string());
                }
                // Otherwise treat as a direct enum literal
                return Some(path);
            }

            // Single-part reference: look up as a variable
            lookup_enum_with_scope(&path, ctx, scope).map(|s| s.to_string())
        }
        Expression::FieldAccess { .. } | Expression::ArrayIndex { .. } => {
            let path = rumoca_ir_ast::expression_component_path(expr)?.to_flat_string();
            lookup_enum_with_scope(&path, ctx, scope).map(ToString::to_string)
        }
        Expression::Parenthesized { inner, .. } => get_enum_expr_value(inner, ctx, scope),
        _ => None,
    }
}

/// Try to evaluate a subscript to a dimension value.
pub fn eval_dimension(sub: &Subscript, ctx: &TypeCheckEvalContext) -> Option<usize> {
    match sub {
        Subscript::Expression(expr) => eval_integer(expr, ctx)
            .and_then(|i| if i >= 0 { Some(i as usize) } else { None })
            .or_else(|| eval_enum_dimension(expr, ctx)),
        Subscript::Range { .. } => None, // Colon dimensions need inference
        Subscript::Empty => None,
    }
}

/// Try to evaluate a subscript to a dimension value with scope-aware lookup.
///
/// This handles the case where dimension expressions reference parameters
/// that need to be looked up in the component's scope. For example, if
/// evaluating `n` for component `a.b.c`, this will try:
/// 1. `a.b.n` (scope prefix + ref)
/// 2. `a.n` (parent scope)
/// 3. `n` (root scope)
///
/// Also handles enumeration types used as dimensions (MLS §10.5):
/// if the expression is a type reference to an enumeration, the dimension
/// size is the number of enumeration literals.
pub fn eval_dimension_with_scope(
    sub: &Subscript,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<usize> {
    match sub {
        Subscript::Expression(expr) => eval_integer_with_scope(expr, ctx, scope)
            .and_then(|i| if i >= 0 { Some(i as usize) } else { None })
            .or_else(|| eval_enum_dimension_with_scope(expr, ctx, scope)),
        Subscript::Range { .. } => None, // Colon dimensions need inference
        Subscript::Empty => None,
    }
}

/// Try to resolve a dimension expression as an enumeration type (MLS §10.5).
///
/// When an enumeration type is used as a dimension (e.g., `Real x[Logic]`),
/// the size of that dimension is the number of enumeration literals.
fn eval_enum_dimension(expr: &Expression, ctx: &TypeCheckEvalContext) -> Option<usize> {
    let ref_path = rumoca_ir_ast::expression_component_path(expr)?.to_flat_string();
    ctx.enum_sizes.get(ref_path.as_str()).copied()
}

/// Try to resolve a dimension expression as an enumeration type with scope-aware lookup.
fn eval_enum_dimension_with_scope(
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<usize> {
    let ref_path = rumoca_ir_ast::expression_component_path(expr)?.to_flat_string();
    lookup_with_scope(&ref_path, scope, &ctx.enum_sizes).copied()
}

/// Try to evaluate an expression to an integer with scope-aware lookup.
///
/// For component references, tries progressively shorter scope prefixes.
pub fn eval_integer_with_scope(
    expr: &Expression,
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<i64> {
    ast_scalar::eval_integer(expr, &TypeCheckScalarAdapter::new(ctx), scope, 0)
}

/// Infer dimensions from an array literal expression.
fn infer_array_dims(
    elements: &[Expression],
    kind: rumoca_core::ArrayConstructor,
    ctx: &(impl DimensionInferenceContext + ?Sized),
    scope: &str,
) -> Option<Vec<usize>> {
    let operands = elements
        .iter()
        .map(|element| infer_dimensions_from_binding_with_scope(element, ctx, scope))
        .collect::<Option<Vec<_>>>()?;
    kind.checked_dimensions(&operands)
}

/// Infer dimensions for `cat(dim, A, B, ...)` concatenation.
fn infer_cat_dims_with_scope(
    args: &[Expression],
    ctx: &(impl DimensionInferenceContext + ?Sized),
    scope: &str,
) -> Option<Vec<usize>> {
    let cat_dim = usize::try_from(ctx.eval_integer(&args[0], scope)?).ok()?;
    if cat_dim < 1 {
        return None;
    }
    let cat_idx = cat_dim - 1;
    let mut result_dims: Option<Vec<usize>> = None;
    for arg in &args[1..] {
        let arg_dims = infer_dimensions_from_binding_with_scope(arg, ctx, scope)?;
        match &mut result_dims {
            None => result_dims = Some(arg_dims),
            Some(dims) => {
                if arg_dims.len() != dims.len() || cat_idx >= dims.len() {
                    return None;
                }
                dims[cat_idx] += arg_dims[cat_idx];
            }
        }
    }
    result_dims
}

/// Scope-aware dimension inference from array-constructing function calls.
fn infer_dims_from_func_with_scope(
    func_name: &str,
    args: &[Expression],
    ctx: &(impl DimensionInferenceContext + ?Sized),
    scope: &str,
) -> Option<Vec<usize>> {
    match func_name {
        "zeros" | "ones" => args
            .iter()
            .map(|a| {
                ctx.eval_integer(a, scope)
                    .and_then(|i| usize::try_from(i).ok())
            })
            .collect(),
        "fill" if args.len() >= 2 => args[1..]
            .iter()
            .map(|a| {
                ctx.eval_integer(a, scope)
                    .and_then(|i| usize::try_from(i).ok())
            })
            .collect(),
        "identity" if args.len() == 1 => usize::try_from(ctx.eval_integer(&args[0], scope)?)
            .ok()
            .map(|n| vec![n, n]),
        "cat" if args.len() >= 2 => infer_cat_dims_with_scope(args, ctx, scope),
        // transpose(A) → swap dimensions
        "transpose" if args.len() == 1 => {
            let dims = infer_dimensions_from_binding_with_scope(&args[0], ctx, scope)?;
            if dims.len() == 2 {
                Some(vec![dims[1], dims[0]])
            } else {
                None
            }
        }
        // diagonal(v) → [n,n] from [n]
        "diagonal" if args.len() == 1 => {
            let dims = infer_dimensions_from_binding_with_scope(&args[0], ctx, scope)?;
            if dims.len() == 1 {
                Some(vec![dims[0], dims[0]])
            } else {
                None
            }
        }
        // symmetric(A) → same dims as A
        "symmetric" if args.len() == 1 => {
            infer_dimensions_from_binding_with_scope(&args[0], ctx, scope)
        }
        // linspace(a, b, n) → [n]
        "linspace" if args.len() == 3 => usize::try_from(ctx.eval_integer(&args[2], scope)?)
            .ok()
            .map(|n| vec![n]),
        // scalar(A) → [] (scalar)
        "scalar" if args.len() == 1 => Some(vec![]),
        // vector(A) → [product(dims)]
        "vector" if args.len() == 1 => {
            let dims = infer_dimensions_from_binding_with_scope(&args[0], ctx, scope)?;
            let total: usize = dims.iter().product();
            Some(vec![total])
        }
        // matrix(A) → [n,m] reshape to 2D
        "matrix" if args.len() == 1 => {
            let dims = infer_dimensions_from_binding_with_scope(&args[0], ctx, scope)?;
            match dims.len() {
                0 => Some(vec![1, 1]),
                1 => Some(vec![dims[0], 1]),
                2 => Some(dims),
                _ => None,
            }
        }
        // cross(a, b) → [3] (cross product is always 3D)
        "cross" if args.len() == 2 => Some(vec![3]),
        // skew(v) → [3,3] from [3]
        "skew" if args.len() == 1 => Some(vec![3, 3]),
        // array(args...) → [len(args)] if all scalars, or [len(args), inner...] if arrays
        "array" if !args.is_empty() => {
            if let Some(inner) = infer_dimensions_from_binding_with_scope(&args[0], ctx, scope) {
                let mut dims = vec![args.len()];
                dims.extend(inner);
                Some(dims)
            } else {
                Some(vec![args.len()])
            }
        }
        // Fallback: infer dimensions from user-defined function output type (MLS §12.4)
        _ => ctx.infer_user_function_dimensions(func_name, args, scope),
    }
}

/// Infer output array dimensions from a user-defined function call (MLS §12.4).
///
/// Looks up the function definition, finds the output variable's dimension
/// expressions, substitutes actual argument values, and evaluates them.
fn infer_dims_from_user_func(
    func_name: &str,
    args: &[Expression],
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Option<Vec<usize>> {
    if ctx.func_eval_depth >= MAX_FUNC_EVAL_DEPTH {
        return None;
    }
    let func_def = lookup_function(func_name, ctx)?;
    if func_def.class_type != ClassType::Function {
        return None;
    }
    let local_ctx = build_func_eval_context(func_def, args, ctx, scope)?;
    let (_, output) = func_def
        .components
        .iter()
        .find(|(_, comp)| matches!(comp.causality, Causality::Output(_)))?;
    // Scalar output (no dimension expressions)
    if output.shape_expr.is_empty() {
        // MLS §12.4.6: scalar functions applied element-wise to arrays.
        // If any actual argument has array dims, the result inherits those dims.
        return Some(find_broadcast_dims(func_def, args, ctx, scope));
    }
    // Evaluate each dimension expression in the local context
    output
        .shape_expr
        .iter()
        .map(|sub| match sub {
            Subscript::Expression(expr) => {
                eval_integer_with_scope(expr, &local_ctx, "").map(|v| v as usize)
            }
            _ => None,
        })
        .collect()
}

/// Find the extra leading dimensions of the actual arguments (MLS §12.4.6).
///
/// A function applied to an actual with more dimensions than its formal
/// parameter declares is applied element-wise over the extra leading
/// dimensions, so the result has the largest such extra shape. Only the
/// dimensions a formal does not itself consume broadcast: an actual bound to
/// a formal of the same rank (a table matrix, an external object) adds none.
fn find_broadcast_dims(
    func_def: &ClassDef,
    args: &[Expression],
    ctx: &TypeCheckEvalContext,
    scope: &str,
) -> Vec<usize> {
    let formal_ranks: Vec<(&str, usize)> = func_def
        .components
        .iter()
        .filter(|(_, comp)| matches!(comp.causality, Causality::Input(_)))
        .map(|(name, comp)| (name.as_str(), comp.shape_expr.len()))
        .collect();
    let mut positional = 0;
    let mut best: Vec<usize> = vec![];
    for arg in args {
        let (formal_rank, expr) = match arg {
            Expression::NamedArgument { name, value, .. } => (
                formal_ranks
                    .iter()
                    .find(|(formal, _)| *formal == name.text.as_ref())
                    .map(|(_, rank)| *rank),
                value.as_ref(),
            ),
            _ => {
                let rank = formal_ranks.get(positional).map(|(_, rank)| *rank);
                positional += 1;
                (rank, arg)
            }
        };
        let Some(formal_rank) = formal_rank else {
            continue;
        };
        if let Some(dims) = infer_dimensions_from_binding_with_scope(expr, ctx, scope) {
            let extra = dims.len().saturating_sub(formal_rank);
            if extra > best.len() {
                best = dims[..extra].to_vec();
            }
        }
    }
    best
}

/// Compute range length from start, step, end.
fn compute_range_len(start: i64, step: i64, end: i64) -> usize {
    if step == 0 {
        return 0;
    }
    if step > 0 {
        if end >= start {
            ((end - start) / step + 1) as usize
        } else {
            0
        }
    } else if start >= end {
        ((start - end) / (-step) + 1) as usize
    } else {
        0
    }
}

/// Compute range length for real-valued ranges.
///
/// MLS range expressions (`start:step:end`) enumerate values while stepping
/// toward the end value; the number of elements is therefore determined by the
/// reachable step count, not by integer-only arithmetic.
fn compute_range_len_real(start: f64, step: f64, end: f64) -> usize {
    const STEP_EPS: f64 = 1e-12;
    if step.abs() <= STEP_EPS {
        return 0;
    }

    let delta = end - start;
    if (step > 0.0 && delta < -STEP_EPS) || (step < 0.0 && delta > STEP_EPS) {
        return 0;
    }

    let n = delta / step;
    if !n.is_finite() {
        return 0;
    }

    // Tolerate minor floating-point roundoff near integer boundaries.
    let eps = (n.abs() * 1e-12).max(1e-12);
    let len = (n + eps).floor() + 1.0;
    if len.is_finite() && len > 0.0 {
        len as usize
    } else {
        0
    }
}

fn infer_range_len_numeric(
    start: &Expression,
    step: Option<&Expression>,
    end: &Expression,
    ctx: &(impl DimensionInferenceContext + ?Sized),
    scope: &str,
) -> Option<usize> {
    let int_start = ctx.eval_integer(start, scope);
    let int_end = ctx.eval_integer(end, scope);
    let int_step = step.map(|x| ctx.eval_integer(x, scope)).unwrap_or(Some(1));
    if let (Some(s), Some(e), Some(st)) = (int_start, int_end, int_step)
        && st != 0
    {
        return Some(compute_range_len(s, st, e));
    }

    let s = ctx.eval_real(start, scope)?;
    let e = ctx.eval_real(end, scope)?;
    let st = step.map(|x| ctx.eval_real(x, scope)).unwrap_or(Some(1.0))?;
    Some(compute_range_len_real(s, st, e))
}
mod dimension_inference;

mod eval_lookup_impl;

#[cfg(test)]
mod function_eval_tests;

mod late_inference;
pub(crate) use late_inference::all_branches_consistent_with_scope;
pub use late_inference::{
    VariabilityLevel, collect_constants, collect_subscript_refs, collect_variable_refs,
    max_variability_in_expr,
};

/// Evaluate an integer expression that reads only constants, each in its own
/// declaration scope (MLS 5.3), without any parameter or instance values.
pub fn eval_integer_of_declared_constants(
    expr: &Expression,
    constants: &rumoca_ir_ast::DeclaredConstants,
) -> Option<i64> {
    let mut ctx = TypeCheckEvalContext::new();
    ctx.declared_constants = constants.clone();
    eval_integer_with_scope(expr, &ctx, "")
}
