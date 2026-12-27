//! User-defined function evaluation for compile-time constant expressions.
//!
//! This module interprets Modelica function algorithm bodies to evaluate
//! user-defined functions with constant arguments at compile time.
//!
//! Implements compile-time constant folding of user-defined functions per MLS:
//! - Pure functions with constant arguments → constant expression (MLS §12.3)
//! - Statement-by-statement interpretation with environment tracking (MLS §12.4)
//! - For loop semantics per MLS §11.2.2.2
//! - While loop semantics per MLS §11.2.2.3
//! - If statement semantics per MLS §11.2.2.1
//! - Assignment semantics per MLS §11.2.1
//! - Recursion and iteration limits for safety

use indexmap::IndexMap;
use rumoca_core::{
    ComponentRefPart, ComponentReference, ComprehensionIndex, Expression, ForIndex, Function,
    Literal, Reference, Span, Statement, StatementBlock, Subscript,
};

use rumoca_core::ExpressionVisitor;

use super::errors::EvalError;
use super::value::Value;
use super::{EvalEnvironment, EvalIndexMap};

mod record_fields;
mod slice_assignment;
mod statement_calls;
use record_fields::{RecordField, record_layout};

use super::DeclaredScalar;
use slice_assignment::assign_array_slice;
use statement_calls::{eval_assert_stmt, eval_fn_call_stmt};

/// Execution limits for function evaluation.
#[derive(Debug, Clone)]
pub struct EvalLimits {
    /// Maximum recursion depth for nested function calls.
    pub recursion_depth: usize,
    /// Maximum total iterations across all loops.
    pub max_iterations: usize,
}

impl Default for EvalLimits {
    fn default() -> Self {
        Self {
            recursion_depth: 256,
            max_iterations: 100_000,
        }
    }
}

/// Evaluation state bundling common parameters to reduce argument count.
#[derive(Clone, Copy)]
pub struct EvalState<'a> {
    pub ctx: &'a dyn EvalEnvironment,
    pub limits: &'a EvalLimits,
    pub depth: usize,
    pub span: Span,
}

/// Control flow during statement execution.
#[derive(Debug, Clone, Copy, PartialEq)]
enum FlowControl {
    /// Normal statement execution, continue to next statement.
    Continue,
    /// Break from current loop.
    Break,
    /// Return from function (output values are ready).
    Return,
}

/// Which declaration list [`FunctionEnv::declare_all`] is binding.
#[derive(Clone, Copy)]
enum DeclaredKind {
    Output,
    Local,
}

/// The order a function's outputs and locals may be bound in on entry.
///
/// MLS 3.6 §12.4.4: the declaration bindings "are executed in an order where a
/// variable is not used before its binding"; the *only* error the rule names is
/// that no such order exists. So this is a topological sort over "declaration
/// `d` reads declaration `e`", seeded in written order so an independent set
/// keeps its declaration order, with a cycle reported by name.
///
/// A declaration's reads include the names its written extent mentions
/// (MLS §12.2), because the shaped default cannot be built before them either.
fn binding_order(
    func: &Function,
    span: Span,
) -> Result<Vec<(DeclaredKind, &rumoca_core::FunctionParam)>, EvalError> {
    let declarations: Vec<(DeclaredKind, &rumoca_core::FunctionParam)> = func
        .outputs
        .iter()
        .map(|output| (DeclaredKind::Output, output))
        .chain(func.locals.iter().map(|local| (DeclaredKind::Local, local)))
        .collect();
    if declarations.len() < 2 {
        return Ok(declarations);
    }
    let position: EvalIndexMap<usize> = declarations
        .iter()
        .enumerate()
        .map(|(index, (_, param))| (param.name.clone(), index))
        .collect();

    let mut ordered = Vec::with_capacity(declarations.len());
    let mut state = vec![VisitState::Unvisited; declarations.len()];
    for index in 0..declarations.len() {
        visit_declaration(
            index,
            &declarations,
            &position,
            &mut state,
            &mut ordered,
            span,
        )?;
    }
    Ok(ordered
        .into_iter()
        .map(|index| declarations[index])
        .collect())
}

#[derive(Clone, Copy, PartialEq)]
enum VisitState {
    Unvisited,
    InProgress,
    Placed,
}

fn visit_declaration(
    index: usize,
    declarations: &[(DeclaredKind, &rumoca_core::FunctionParam)],
    position: &EvalIndexMap<usize>,
    state: &mut [VisitState],
    ordered: &mut Vec<usize>,
    span: Span,
) -> Result<(), EvalError> {
    match state[index] {
        VisitState::Placed => return Ok(()),
        VisitState::InProgress => {
            return Err(EvalError::CircularDependency {
                path: declarations[index].1.name.clone(),
                span,
            });
        }
        VisitState::Unvisited => {}
    }
    state[index] = VisitState::InProgress;
    for read in declaration_reads(declarations[index].1) {
        let Some(dependency) = position.get(&read).copied() else {
            continue;
        };
        if dependency != index {
            visit_declaration(dependency, declarations, position, state, ordered, span)?;
        }
    }
    state[index] = VisitState::Placed;
    ordered.push(index);
    Ok(())
}

/// Every name the declaration of `param` reads: its binding and its extents.
fn declaration_reads(param: &rumoca_core::FunctionParam) -> Vec<String> {
    let mut reads = ReferenceCollector::default();
    if let Some(default) = &param.default {
        reads.visit_expression(default);
    }
    for subscript in &param.shape_expr {
        reads.visit_subscript(subscript);
    }
    reads.names
}

#[derive(Default)]
struct ReferenceCollector {
    names: Vec<String>,
}

impl rumoca_core::ExpressionVisitor for ReferenceCollector {
    fn visit_var_ref(&mut self, name: &rumoca_core::Reference, subscripts: &[Subscript]) {
        self.names.push(name.as_str().to_string());
        self.walk_var_ref(name, subscripts);
    }

    /// Walks function parameters and bodies, which never hold a model's
    /// shared call result.
    fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}
}

/// The structured root of one variable read: its resolved declaration
/// identity when the reference carries one, and its leading declared segment.
struct ReadRoot {
    def_id: Option<rumoca_core::DefId>,
    segment: String,
}

/// Structured roots of every read in `param`'s default and extents.
fn default_read_roots(param: &rumoca_core::FunctionParam) -> Vec<ReadRoot> {
    #[derive(Default)]
    struct ReadRootCollector {
        roots: Vec<ReadRoot>,
    }
    impl rumoca_core::ExpressionVisitor for ReadRootCollector {
        fn visit_var_ref(&mut self, name: &rumoca_core::Reference, subscripts: &[Subscript]) {
            self.roots.push(ReadRoot {
                def_id: name.root_def_id(),
                segment: name
                    .segments()
                    .first()
                    .map_or_else(|| name.as_str().to_string(), ToString::to_string),
            });
            self.walk_var_ref(name, subscripts);
        }

        /// A parameter's default and extents never hold a model's shared
        /// call result.
        fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}
    }
    let mut reads = ReadRootCollector::default();
    if let Some(default) = &param.default {
        reads.visit_expression(default);
    }
    for subscript in &param.shape_expr {
        reads.visit_subscript(subscript);
    }
    reads.roots
}

/// Function execution environment with mutable variable bindings.
struct FunctionEnv {
    /// Input parameters (bound from arguments).
    inputs: IndexMap<String, Value>,
    /// Output variables (assigned by function body).
    outputs: IndexMap<String, Value>,
    /// Local/protected variables.
    locals: IndexMap<String, Value>,
    source_iterators: Vec<(rumoca_core::IndexBinderProvenance, String, Value)>,
    source_iterator_declarations: std::collections::HashSet<rumoca_core::DefId>,
    /// The declared fields of each scalar record output or local declared
    /// without a binding, from its record constructor; `None` when no
    /// constructor is in scope, so no field layout is known.
    record_layouts: IndexMap<String, Option<Vec<RecordField>>>,
    /// The predefined scalar type of every input, output and local whose
    /// declared type is one; a value stored in it is converted to that type.
    declared: IndexMap<String, DeclaredScalar>,
}

/// Function-call argument after expression evaluation.
#[derive(Debug, Clone)]
pub struct FunctionCallArg {
    pub name: Option<String>,
    pub value: Value,
}

impl FunctionCallArg {
    pub fn positional(value: Value) -> Self {
        Self { name: None, value }
    }

    pub fn named(name: String, value: Value) -> Self {
        Self {
            name: Some(name),
            value,
        }
    }
}

impl FunctionEnv {
    fn new_with_call_args(
        func: &Function,
        args: Vec<FunctionCallArg>,
        eval: &EvalState<'_>,
    ) -> Result<Self, EvalError> {
        // Without the model's predefined type identities no declared type is
        // known, and values are stored as computed.
        let declared: IndexMap<String, DeclaredScalar> = match eval.ctx.predefined_types() {
            Some(predefined) => func
                .inputs
                .iter()
                .chain(&func.outputs)
                .chain(&func.locals)
                .filter_map(|param| {
                    DeclaredScalar::of(&param.effective_type, &predefined)
                        .map(|declared| (param.name.clone(), declared))
                })
                .collect(),
            None => IndexMap::new(),
        };
        let mut inputs = Self::bind_inputs(func, args, eval.span)?;
        for (name, value) in &mut inputs {
            if let Some(declared) = declared.get(name) {
                *value =
                    declared.convert(std::mem::replace(value, Value::Integer(0)), eval.span)?;
            }
        }
        let mut env = Self {
            inputs,
            outputs: IndexMap::new(),
            locals: IndexMap::new(),
            source_iterators: Vec::new(),
            source_iterator_declarations: std::collections::HashSet::new(),
            record_layouts: IndexMap::new(),
            declared,
        };
        env.bind_omitted_input_defaults(func, eval)?;
        env.declare_all(func, eval)?;
        Ok(env)
    }

    /// Bind every omitted input formal to its declared default (MLS §12.4.1).
    ///
    /// A default is an expression over the function's other formals, and MLS
    /// §12.4.4's ordering rule applies: the defaults run in an order where no
    /// formal is read before its binding, an error being reported only when
    /// no such order exists.
    ///
    /// The order is established by dependency proof, never by trying an
    /// evaluation: every name a function declares shadows the outer scope
    /// for the whole body (MLS §12.2), including while its own binding is
    /// still pending, so evaluating a default whose reads are unproven could
    /// fall through a pending formal to a same-named context value and bind
    /// a value the program never selected. A default is evaluated only once
    /// every declared-name root it reads is bound in this environment;
    /// reads of undeclared names legitimately consult the enclosing
    /// context. When no pending default is provably ready, the cycle is
    /// reported. An evaluation error fails the call closed — a type zero is
    /// never substituted for a declared default.
    fn bind_omitted_input_defaults(
        &mut self,
        func: &Function,
        eval: &EvalState<'_>,
    ) -> Result<(), EvalError> {
        let mut pending: Vec<&rumoca_core::FunctionParam> = func
            .inputs
            .iter()
            .filter(|param| !self.inputs.contains_key(&param.name))
            .collect();
        while !pending.is_empty() {
            let ready = pending
                .iter()
                .position(|param| self.default_dependencies_bound(param, func));
            let Some(ready) = ready else {
                return Err(EvalError::CircularDependency {
                    path: pending[0].name.clone(),
                    span: eval.span,
                });
            };
            let param = pending.remove(ready);
            let default = param
                .default
                .as_ref()
                .expect("bind_inputs proved every unbound formal has a default");
            let value = eval_expr_in_function(default, self, eval)?;
            let value = self.declared_value(&param.name, value, eval.span)?;
            self.inputs.insert(param.name.clone(), value);
        }
        Ok(())
    }

    /// Whether every declared entity `param`'s default reads is already bound
    /// in this environment.
    ///
    /// The relation is built from each read's structured root: its resolved
    /// declaration `DefId` matched against `FunctionParam.def_id` where both
    /// carry identity, and its leading `Reference::segments()` entry only for
    /// identity-absent synthetic fixtures. A root that selects no declared
    /// entity is an enclosing-scope name and may consult the context — but in
    /// a function whose formals carry identity, an identity-absent root
    /// proves nothing and fails closed as unready.
    fn default_dependencies_bound(
        &self,
        param: &rumoca_core::FunctionParam,
        func: &Function,
    ) -> bool {
        let declared = || {
            func.inputs
                .iter()
                .chain(func.outputs.iter())
                .chain(func.locals.iter())
        };
        let function_carries_identity = declared().any(|entry| entry.def_id.is_some());
        default_read_roots(param).iter().all(|root| {
            let selected = declared().find(|entry| match (root.def_id, entry.def_id) {
                (Some(read), Some(declared)) => read == declared,
                // Name selection exists solely for wholly identity-absent
                // synthetic fixtures; a mixed pair proves nothing and never
                // selects.
                (None, None) => !function_carries_identity && entry.name == root.segment,
                _ => false,
            });
            match selected {
                Some(entry) => self.inputs.contains_key(&entry.name),
                None => root.def_id.is_some() || !function_carries_identity,
            }
        })
    }

    /// Bind input arguments to parameters.
    fn bind_inputs(
        func: &Function,
        args: Vec<FunctionCallArg>,
        span: Span,
    ) -> Result<IndexMap<String, Value>, EvalError> {
        let mut inputs = IndexMap::new();
        let mut next_positional = 0;
        let mut seen_named = false;

        for arg in args {
            match arg.name {
                Some(name) => {
                    seen_named = true;
                    Self::bind_named_input(func, &mut inputs, name, arg.value, span)?;
                }
                None => {
                    Self::bind_positional_input(
                        func,
                        &mut inputs,
                        next_positional,
                        seen_named,
                        arg.value,
                        span,
                    )?;
                    next_positional += 1;
                }
            }
        }

        for param in &func.inputs {
            if inputs.contains_key(&param.name) || param.default.is_some() {
                // An omitted formal with a declared default is bound by
                // bind_omitted_input_defaults once the explicit actuals are
                // in place.
                continue;
            }
            return Err(EvalError::function_error(
                format!(
                    "missing required argument {} for function {}",
                    param.name, func.name
                ),
                span,
            ));
        }
        Ok(inputs)
    }

    fn bind_named_input(
        func: &Function,
        inputs: &mut IndexMap<String, Value>,
        name: String,
        value: Value,
        span: Span,
    ) -> Result<(), EvalError> {
        if !func.inputs.iter().any(|param| param.name == name) {
            return Err(EvalError::function_error(
                format!("unknown named argument {name} for function {}", func.name),
                span,
            ));
        }
        if inputs.insert(name.clone(), value).is_some() {
            return Err(EvalError::function_error(
                format!("duplicate argument {name} for function {}", func.name),
                span,
            ));
        }
        Ok(())
    }

    fn bind_positional_input(
        func: &Function,
        inputs: &mut IndexMap<String, Value>,
        next_positional: usize,
        seen_named: bool,
        value: Value,
        span: Span,
    ) -> Result<(), EvalError> {
        if seen_named {
            return Err(EvalError::function_error(
                format!("positional argument after named argument in {}", func.name),
                span,
            ));
        }
        let Some(param) = func.inputs.get(next_positional) else {
            return Err(EvalError::function_error(
                format!("too many arguments for function {}", func.name),
                span,
            ));
        };
        if inputs.insert(param.name.clone(), value).is_some() {
            return Err(EvalError::function_error(
                format!(
                    "duplicate argument {} for function {}",
                    param.name, func.name
                ),
                span,
            ));
        }
        Ok(())
    }

    /// Bind a function's declared outputs and locals on entry.
    ///
    /// MLS 3.6 §12.4.4 makes a declaration equation inside a function the value
    /// the component holds on entry, and fixes the order they run in: the
    /// bindings "are executed in an order where a variable is not used before
    /// its binding", an error being reported only when no such order exists.
    /// That is a topological order over the declarations, not the written one —
    /// `Integer a = b + 1; Integer b = 2;` is a legal acyclic program OMC folds
    /// to `3`, so evaluating in declaration order would refuse it. A cycle is
    /// the one case §12.4.4 calls an error, and it is reported by name.
    ///
    /// Substituting a type default for a declaration that *has* a binding is
    /// what silently folded `Integer mBasic = integer(m/n)` to `0`, so a
    /// binding that cannot be evaluated propagates its error and the whole call
    /// refuses to fold: there is no second value the entry state could take.
    ///
    /// A declaration without a binding gets the zero of its declared shape,
    /// which is the value the DAE lowering creates for it and the container a
    /// later `y[i] := …` writes into.
    fn declare_all(&mut self, func: &Function, eval: &EvalState<'_>) -> Result<(), EvalError> {
        for (kind, param) in binding_order(func, eval.span)? {
            let value = match &param.default {
                Some(default) => eval_expr_in_function(default, self, eval)?,
                None => self.shaped_default(param, eval)?,
            };
            let value = self.declared_value(&param.name, value, eval.span)?;
            // A scalar record keeps its declared field layout whether it is
            // declared with a binding or not (MLS 3.6 §11.2.1).
            if param.type_class == Some(rumoca_core::ClassType::Record)
                && param.dimensions().is_empty()
            {
                self.record_layouts
                    .insert(param.name.clone(), record_layout(param, eval));
            }
            match kind {
                DeclaredKind::Output => self.outputs.insert(param.name.clone(), value),
                DeclaredKind::Local => self.locals.insert(param.name.clone(), value),
            };
        }
        Ok(())
    }

    /// The zero of `param`'s declared shape, for a declaration with no binding.
    ///
    /// A declared extent is now read from the call's own bound inputs
    /// (MLS §12.2), so the size of the container about to be allocated is
    /// decided by model values. The evaluator's element budget bounds that
    /// decision and reports a form it will not fold rather than materializing
    /// whatever the model asked for.
    fn shaped_default(
        &self,
        param: &rumoca_core::FunctionParam,
        eval: &EvalState<'_>,
    ) -> Result<Value, EvalError> {
        let dimensions = self.declared_dimensions(param, eval)?;
        // A scalar record component starts with no field values; its fields
        // are assigned one by one (MLS 3.6 §11.2.1).
        if dimensions.is_empty() && param.type_class == Some(rumoca_core::ClassType::Record) {
            return Ok(Value::Record(IndexMap::new()));
        }
        let budget = i64::try_from(eval.limits.max_iterations).unwrap_or(i64::MAX);
        let elements = dimensions
            .iter()
            .try_fold(1_i64, |total, extent| total.checked_mul(*extent));
        if elements.is_none_or(|elements| elements > budget) {
            return Err(EvalError::UnsupportedExpression {
                kind: format!(
                    "declared extent {dimensions:?} of `{}` is beyond the \
                     constant-evaluation element budget",
                    param.name
                ),
                span: eval.span,
            });
        }
        Ok(type_default_value(&param.type_name, &dimensions))
    }

    /// The declared extent of `param` in the environment bound so far.
    ///
    /// MLS 3.6 §12.2 admits a function component's array dimension "given by
    /// the input formal parameters", so `output Real orientation[m]` only has
    /// an extent once `m` is bound. `effective_type` can only carry the extent
    /// of a declaration whose dimensions are literal, and reports `0` for the
    /// rest; the written `shape_expr` is what actually names `m`.
    ///
    /// An extent this environment cannot settle refuses the call, exactly as an
    /// unsettleable binding does. Falling back to the declared `0` built an
    /// *empty* container that `size()` and a later loop then read as the
    /// component's real extent — a wrong value, not a missing one.
    fn declared_dimensions(
        &self,
        param: &rumoca_core::FunctionParam,
        eval: &EvalState<'_>,
    ) -> Result<Vec<i64>, EvalError> {
        let declared = param.dimensions();
        if param.shape_expr.len() != declared.len() {
            return Ok(declared.to_vec());
        }
        param
            .shape_expr
            .iter()
            .zip(declared)
            .map(|(subscript, fallback)| self.declared_extent(param, subscript, *fallback, eval))
            .collect()
    }

    /// One declared dimension of `param`.
    fn declared_extent(
        &self,
        param: &rumoca_core::FunctionParam,
        subscript: &Subscript,
        fallback: i64,
        eval: &EvalState<'_>,
    ) -> Result<i64, EvalError> {
        let extent = match subscript {
            Subscript::Index { value, .. } => *value,
            // A written dimension that is a plain `:` carries no extent at all,
            // so there is nothing for this environment to settle.
            Subscript::Colon { .. } => fallback,
            Subscript::Expr { expr, .. } => {
                let value = eval_expr_in_function(expr, self, eval)?;
                value.as_integer().ok_or_else(|| {
                    EvalError::type_mismatch("Integer", value.type_name(), eval.span)
                })?
            }
        };
        if extent < 0 {
            return Err(EvalError::function_error(
                format!(
                    "declared dimension of `{}` evaluates to the negative extent {extent}",
                    param.name
                ),
                eval.span,
            ));
        }
        Ok(extent)
    }

    /// Look up a variable by name (checks inputs, outputs, locals).
    fn get(&self, name: &str) -> Option<&Value> {
        self.inputs
            .get(name)
            .or_else(|| self.outputs.get(name))
            .or_else(|| self.locals.get(name))
    }

    /// `value` converted to the declared scalar type of `name`, when that is
    /// a predefined type (see [`DeclaredScalar::convert`]).
    fn declared_value(&self, name: &str, value: Value, span: Span) -> Result<Value, EvalError> {
        match self.declared.get(name) {
            Some(declared) => declared.convert(value, span),
            None => Ok(value),
        }
    }

    /// Set a variable value (must be output or local, not input), converted
    /// to its declared type; `Ok(false)` when `name` is not an output or a
    /// local.
    fn set(&mut self, name: &str, value: Value, span: Span) -> Result<bool, EvalError> {
        let value = self.declared_value(name, value, span)?;
        let slot = match self.outputs.get_mut(name) {
            Some(slot) => slot,
            None => match self.locals.get_mut(name) {
                Some(slot) => slot,
                None => return Ok(false),
            },
        };
        *slot = value;
        Ok(true)
    }

    /// Get the return value (single output or tuple of outputs).
    fn return_value(&self, span: Span) -> Result<Value, EvalError> {
        let mut outputs = self
            .outputs
            .iter()
            .map(|(name, value)| self.complete_record(name, value, span))
            .collect::<Result<Vec<_>, _>>()?;
        if outputs.len() == 1 {
            outputs.pop().ok_or_else(|| {
                EvalError::function_error("single-output function has no output slot", span)
            })
        } else {
            // Multiple outputs -> tuple/array
            Ok(Value::Array(outputs))
        }
    }
}

/// Create a default value for a given type.
fn type_default_value(type_name: &str, dims: &[i64]) -> Value {
    let scalar = match type_name {
        "Real" => Value::Real(0.0),
        "Integer" => Value::Integer(0),
        "Boolean" => Value::Bool(false),
        "String" => Value::String(String::new()),
        _ => Value::Real(0.0), // Default to Real for unknown types
    };

    if dims.is_empty() {
        scalar
    } else {
        create_array_value(&scalar, dims)
    }
}

/// Create a multi-dimensional array filled with a default value.
fn create_array_value(default: &Value, dims: &[i64]) -> Value {
    if dims.is_empty() {
        default.clone()
    } else {
        let size = dims[0] as usize;
        let inner = create_array_value(default, &dims[1..]);
        Value::Array(vec![inner; size])
    }
}

/// Evaluate a user-defined function with constant arguments.
///
/// Returns the function result or an error if evaluation fails.
pub fn eval_function(
    func: &Function,
    args: Vec<Value>,
    ctx: &dyn EvalEnvironment,
    limits: &EvalLimits,
    depth: usize,
    span: Span,
) -> Result<Value, EvalError> {
    let args = args.into_iter().map(FunctionCallArg::positional).collect();
    eval_function_with_call_args(func, args, ctx, limits, depth, span)
}

/// The declared rank of the formal input an argument binds, if it names one.
fn bound_input_rank(func: &Function, position: usize, arg: &FunctionCallArg) -> Option<usize> {
    let input = match &arg.name {
        Some(name) => func.inputs.iter().find(|input| &input.name == name)?,
        None => func.inputs.get(position)?,
    };
    Some(input.dimensions().len().max(input.shape_expr.len()))
}

fn value_rank(value: &Value) -> usize {
    match value {
        Value::Array(elements) => 1 + elements.first().map_or(0, value_rank),
        _ => 0,
    }
}

/// MLS 3.7 §12.4.6: a function with one output called with arguments of
/// higher rank than their formal inputs applies element-wise over the extra
/// leading dimension. Returns that extent, which every such argument must
/// share, or `None` for an ordinary call.
fn vectorized_extent(
    func: &Function,
    args: &[FunctionCallArg],
    span: Span,
) -> Result<Option<usize>, EvalError> {
    let mut extent = None;
    for (position, arg) in args.iter().enumerate() {
        let Some(rank) = bound_input_rank(func, position, arg) else {
            continue;
        };
        if value_rank(&arg.value) <= rank {
            continue;
        }
        let Value::Array(elements) = &arg.value else {
            unreachable!("a value of positive rank is an array")
        };
        if extent.is_some_and(|extent| extent != elements.len()) {
            return Err(EvalError::function_error(
                format!(
                    "vectorized call of {} has arguments of different sizes",
                    func.name
                ),
                span,
            ));
        }
        extent = Some(elements.len());
    }
    if extent.is_some() && func.outputs.len() != 1 {
        return Err(EvalError::function_error(
            format!(
                "{} has {} outputs and cannot be applied element-wise",
                func.name,
                func.outputs.len()
            ),
            span,
        ));
    }
    Ok(extent)
}

/// The argument of element `element` of a vectorized call: the element of an
/// argument of higher rank than its formal, every other argument unchanged.
fn element_call_arg(
    func: &Function,
    position: usize,
    arg: &FunctionCallArg,
    element: usize,
) -> FunctionCallArg {
    let vectorized =
        bound_input_rank(func, position, arg).is_some_and(|rank| value_rank(&arg.value) > rank);
    match &arg.value {
        Value::Array(elements) if vectorized => FunctionCallArg {
            name: arg.name.clone(),
            value: elements[element].clone(),
        },
        _ => arg.clone(),
    }
}

/// Evaluate a user-defined function with already evaluated positional/named arguments.
pub fn eval_function_with_call_args(
    func: &Function,
    args: Vec<FunctionCallArg>,
    ctx: &dyn EvalEnvironment,
    limits: &EvalLimits,
    depth: usize,
    span: Span,
) -> Result<Value, EvalError> {
    if depth > limits.recursion_depth {
        return Err(EvalError::function_error(
            format!(
                "recursion depth exceeded ({}) in function {}",
                limits.recursion_depth, func.name
            ),
            span,
        ));
    }
    // Refused before any environment or result construction: a body the
    // evaluator cannot execute must never yield the zero-valued outputs an
    // empty environment would produce.
    let translation_read = foreign_reads::translation_read(func, ctx);
    if !func.pure && translation_read.is_none() {
        return Err(EvalError::not_constant(
            format!("impure function: {}", func.name),
            span,
        ));
    }
    if func.external.is_some() && translation_read.is_none() {
        return Err(EvalError::not_constant(
            format!("external function: {}", func.name),
            span,
        ));
    }

    if let Some(extent) = vectorized_extent(func, &args, span)? {
        return (0..extent)
            .map(|element| {
                let args = args
                    .iter()
                    .enumerate()
                    .map(|(position, arg)| element_call_arg(func, position, arg, element))
                    .collect();
                eval_function_with_call_args(func, args, ctx, limits, depth, span)
            })
            .collect::<Result<Vec<_>, _>>()
            .map(Value::Array);
    }
    let eval = EvalState {
        ctx,
        limits,
        depth,
        span,
    };
    let mut env = FunctionEnv::new_with_call_args(func, args, &eval)?;
    if let Some((read, resources)) = translation_read {
        foreign_reads::execute(func, read, resources, &mut env, &eval)?;
        return env.return_value(span);
    }
    if func.is_constructor {
        return record_constructor_value(func, &env, span);
    }
    let mut iteration_count = 0;
    let mut state = StmtState {
        env: &mut env,
        iteration_count: &mut iteration_count,
    };

    for stmt in func.body.iter() {
        let flow = eval_statement(stmt, &mut state, &eval)?;
        match flow {
            FlowControl::Return => break,
            FlowControl::Break => {
                return Err(EvalError::function_error(
                    "break outside of loop".to_string(),
                    span,
                ));
            }
            FlowControl::Continue => {}
        }
    }

    env.return_value(span)
}

/// The record a record-constructor call folds to.
///
/// MLS 3.6 §12.6: the implicitly defined record constructor takes the record's
/// declared components as its inputs and returns an instance of the record, so
/// the call is the record built from the bound arguments in declaration order.
/// It has no algorithm to interpret and no output formal parameter, and reading
/// it as an ordinary function is what folded `Complex(re, im)` to the empty
/// tuple of its (absent) outputs.
fn record_constructor_value(
    func: &Function,
    env: &FunctionEnv,
    span: Span,
) -> Result<Value, EvalError> {
    let mut fields = IndexMap::with_capacity(func.inputs.len());
    for component in &func.inputs {
        let value = env.inputs.get(&component.name).ok_or_else(|| {
            EvalError::function_error(
                format!(
                    "record constructor {} has no value for component {}",
                    func.name, component.name
                ),
                span,
            )
        })?;
        fields.insert(component.name.clone(), value.clone());
    }
    Ok(Value::Record(fields))
}

/// Mutable state during statement evaluation.
struct StmtState<'a> {
    env: &'a mut FunctionEnv,
    iteration_count: &'a mut usize,
}

/// Evaluate a statement, returning control flow indication.
fn eval_statement(
    stmt: &Statement,
    state: &mut StmtState<'_>,
    eval: &EvalState<'_>,
) -> Result<FlowControl, EvalError> {
    match stmt {
        Statement::Empty { .. } => Ok(FlowControl::Continue),
        Statement::Assignment { comp, value, .. } => eval_assignment(comp, value, state.env, eval),
        Statement::Return { .. } => Ok(FlowControl::Return),
        Statement::Break { .. } => Ok(FlowControl::Break),
        Statement::If {
            cond_blocks,
            else_block,
            ..
        } => eval_if_statement(cond_blocks, else_block, state, eval),
        Statement::For {
            indices, equations, ..
        } => eval_for_statement(indices, equations, state, eval),
        Statement::While { block, .. } => eval_while_statement(block, state, eval),
        Statement::FunctionCall {
            comp,
            args,
            outputs,
            span,
        } => eval_fn_call_stmt(comp, args, outputs, state.env, eval, *span),
        Statement::When { .. } => Err(EvalError::not_constant(
            "when statement in function",
            eval.span,
        )),
        Statement::Assert {
            condition,
            message,
            level,
            span,
        } => eval_assert_stmt(condition, message, level.as_deref(), state.env, eval, *span),
        Statement::Reinit { .. } => Ok(FlowControl::Continue),
    }
}

/// Evaluate an assignment statement.
fn eval_assignment(
    comp: &ComponentReference,
    value: &Expression,
    env: &mut FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<FlowControl, EvalError> {
    let val = eval_expr_in_function(value, env, eval)?;
    // MLS 3.6 §10.5 "Indexing": "The array indexing operator `name[…]` is used
    // to access array elements for retrieval of their values or for updating
    // these values." So `y[i] := e` and `y[a:b] := e` update elements of `y`;
    // the whole-value assignment below is reachable only for an unsubscripted
    // target. Dispatching on the joined name first made `orientation[1:3] := v`
    // replace the whole vector with `v`, which folded `symmetricOrientation(6)`
    // to three elements instead of six.
    if let Some((base_name, subscripts)) = parse_subscripted_assignment(comp) {
        assign_subscripted(env, &base_name, &subscripts, val, eval)?;
        return Ok(FlowControl::Continue);
    }
    let name = component_ref_to_name(comp);
    let assigned = match comp.parts() {
        // MLS 3.6 §11.2.1: the target may select a field of a record
        // component, so `head.m := e` writes the field `m` of `head`.
        [root, fields @ ..] if !fields.is_empty() && fields.iter().all(|f| f.subs.is_empty()) => {
            env.set_field(&root.ident, fields, val, eval.span)?
        }
        _ => env.set(&name, val, eval.span)?,
    };
    if assigned {
        return Ok(FlowControl::Continue);
    }
    Err(EvalError::function_error(
        format!("cannot assign to variable: {}", name),
        eval.span,
    ))
}

/// Assign through a subscripted target, writing into the component's value.
fn assign_subscripted(
    env: &mut FunctionEnv,
    base_name: &str,
    subscripts: &[Subscript],
    value: Value,
    eval: &EvalState<'_>,
) -> Result<(), EvalError> {
    if has_nonliteral_subscript(subscripts) {
        return assign_array_slice(env, base_name, subscripts, value, eval);
    }
    let indices = eval_subscript_indices(subscripts, env, eval)?;
    assign_array_element(env, base_name, &indices, value, eval)
}

/// Evaluate an if statement.
fn eval_if_statement(
    cond_blocks: &[StatementBlock],
    else_block: &Option<Vec<Statement>>,
    state: &mut StmtState<'_>,
    eval: &EvalState<'_>,
) -> Result<FlowControl, EvalError> {
    for block in cond_blocks {
        let cond_val = eval_expr_in_function(&block.cond, state.env, eval)?;
        let is_true = cond_val
            .as_bool()
            .ok_or_else(|| EvalError::type_mismatch("Boolean", cond_val.type_name(), eval.span))?;
        if is_true {
            return eval_stmt_list(&block.stmts, state, eval);
        }
    }
    // All conditions false, execute else branch
    if let Some(else_stmts) = else_block {
        return eval_stmt_list(else_stmts, state, eval);
    }
    Ok(FlowControl::Continue)
}

/// Evaluate a list of statements.
fn eval_stmt_list(
    stmts: &[Statement],
    state: &mut StmtState<'_>,
    eval: &EvalState<'_>,
) -> Result<FlowControl, EvalError> {
    for stmt in stmts {
        let flow = eval_statement(stmt, state, eval)?;
        if flow != FlowControl::Continue {
            return Ok(flow);
        }
    }
    Ok(FlowControl::Continue)
}

/// Assign function outputs to variables.
fn assign_fn_outputs(
    outputs: &[Option<ComponentReference>],
    result: Value,
    env: &mut FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<(), EvalError> {
    match &result {
        Value::Array(arr) if arr.len() == outputs.len() => {
            assign_multiple_outputs(outputs, arr, env, eval)
        }
        _ if outputs.len() == 1 => {
            if let Some(output) = &outputs[0] {
                assign_single_output(output, result, env, eval)
            } else {
                Ok(())
            }
        }
        _ => Err(EvalError::function_error(
            format!(
                "function output count mismatch: expected {}, got {:?}",
                outputs.len(),
                result
            ),
            eval.span,
        )),
    }
}

/// Assign multiple outputs from array result.
fn assign_multiple_outputs(
    outputs: &[Option<ComponentReference>],
    arr: &[Value],
    env: &mut FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<(), EvalError> {
    for (output, val) in outputs.iter().zip(arr.iter()) {
        let Some(output) = output else {
            continue;
        };
        let name = component_ref_to_name(output);
        if !env.set(&name, val.clone(), eval.span)? {
            return Err(EvalError::function_error(
                format!("cannot assign to output variable: {}", name),
                eval.span,
            ));
        }
    }
    Ok(())
}

/// Assign single output from result.
fn assign_single_output(
    output: &ComponentReference,
    result: Value,
    env: &mut FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<(), EvalError> {
    let name = component_ref_to_name(output);
    if !env.set(&name, result, eval.span)? {
        return Err(EvalError::function_error(
            format!("cannot assign to output variable: {}", name),
            eval.span,
        ));
    }
    Ok(())
}

/// Evaluate a for loop.
fn eval_for_statement(
    indices: &[ForIndex],
    body: &[Statement],
    state: &mut StmtState<'_>,
    eval: &EvalState<'_>,
) -> Result<FlowControl, EvalError> {
    if indices.is_empty() {
        return Ok(FlowControl::Continue);
    }
    let index = &indices[0];
    let var_name = index.ident.to_string();
    let range_values = eval_range_expr(&index.range, state.env, eval)?;
    let original = state.env.locals.get(&var_name).cloned();

    let result = eval_for_loop_body(
        &var_name,
        &range_values,
        indices,
        body,
        state,
        eval,
        &original,
    );

    // Restore original value
    restore_loop_var(state.env, &var_name, original);
    result
}

/// Execute the for loop iterations.
fn eval_for_loop_body(
    var_name: &str,
    range_values: &[Value],
    indices: &[ForIndex],
    body: &[Statement],
    state: &mut StmtState<'_>,
    eval: &EvalState<'_>,
    original: &Option<Value>,
) -> Result<FlowControl, EvalError> {
    for val in range_values {
        check_iteration_limit(state.iteration_count, eval)?;
        state.env.locals.insert(var_name.to_string(), val.clone());

        let flow = if indices.len() > 1 {
            eval_for_statement(&indices[1..], body, state, eval)?
        } else {
            eval_stmt_list(body, state, eval)?
        };

        match flow {
            FlowControl::Break => break,
            FlowControl::Return => {
                restore_loop_var(state.env, var_name, original.clone());
                return Ok(FlowControl::Return);
            }
            FlowControl::Continue => {}
        }
    }
    Ok(FlowControl::Continue)
}

/// Check iteration limit and increment counter.
fn check_iteration_limit(
    iteration_count: &mut usize,
    eval: &EvalState<'_>,
) -> Result<(), EvalError> {
    *iteration_count += 1;
    if *iteration_count > eval.limits.max_iterations {
        return Err(EvalError::function_error(
            format!(
                "iteration limit exceeded ({}) in function",
                eval.limits.max_iterations
            ),
            eval.span,
        ));
    }
    Ok(())
}

/// Restore loop variable to original value or remove it.
fn restore_loop_var(env: &mut FunctionEnv, var_name: &str, original: Option<Value>) {
    if let Some(orig) = original {
        env.locals.insert(var_name.to_string(), orig);
    } else {
        env.locals.swap_remove(var_name);
    }
}

/// Evaluate a while loop.
fn eval_while_statement(
    block: &StatementBlock,
    state: &mut StmtState<'_>,
    eval: &EvalState<'_>,
) -> Result<FlowControl, EvalError> {
    loop {
        check_iteration_limit(state.iteration_count, eval)?;

        let cond_val = eval_expr_in_function(&block.cond, state.env, eval)?;
        let is_true = cond_val
            .as_bool()
            .ok_or_else(|| EvalError::type_mismatch("Boolean", cond_val.type_name(), eval.span))?;

        if !is_true {
            break;
        }

        let flow = eval_stmt_list(&block.stmts, state, eval)?;
        match flow {
            FlowControl::Break => return Ok(FlowControl::Continue),
            FlowControl::Return => return Ok(FlowControl::Return),
            FlowControl::Continue => {}
        }
    }
    Ok(FlowControl::Continue)
}

/// Evaluate an expression in function context (has access to locals).
fn eval_expr_in_function(
    expr: &Expression,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    let eval_state = EvalState {
        span: expr.span().unwrap_or(eval.span),
        ..*eval
    };
    let eval = &eval_state;
    match expr {
        Expression::Empty { .. } => Err(EvalError::UnsupportedExpression {
            kind: "empty expression".to_string(),
            span: eval.span,
        }),
        // Shared call results are entries of a model's bindings; a function
        // body never holds one, so meeting one here is refused by name.
        Expression::CallResult { id, .. } => Err(EvalError::UnresolvedCallResult {
            id: *id,
            span: eval.span,
        }),
        Expression::Literal { value: literal, .. } => eval_literal(literal),
        Expression::VarRef {
            name, subscripts, ..
        } => eval_var_ref(name, subscripts, env, eval),
        Expression::Binary { op, lhs, rhs, .. } => eval_binary(op, lhs, rhs, env, eval),
        Expression::Unary { op, rhs, .. } => eval_unary(op, rhs, env, eval),
        Expression::FunctionCall { name, args, .. } => eval_fn_call_expr(name, args, env, eval),
        Expression::StringConversion { .. } => Err(EvalError::UnsupportedExpression {
            kind: "predefined String conversion".to_string(),
            span: eval.span,
        }),
        Expression::BuiltinCall { function, args, .. } => {
            let arg_values: Vec<Value> = args
                .iter()
                .map(|arg| eval_expr_in_function(arg, env, eval))
                .collect::<Result<_, _>>()?;
            super::builtins::eval_builtin_within(
                function.name(),
                &arg_values,
                eval.span,
                eval.limits.max_iterations,
            )
        }
        Expression::Array { elements, kind, .. } => {
            let values = eval_array_values(elements, env, eval)?;
            super::array_construction::construct(values, *kind, eval.span)
        }
        Expression::Range {
            start, step, end, ..
        } => eval_range_expr_inline(start, step, end, env, eval),
        Expression::If {
            branches,
            else_branch,
            ..
        } => eval_if_expr(branches, else_branch, env, eval),
        Expression::Index {
            base, subscripts, ..
        } => eval_array_index(base, subscripts, env, eval),
        Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } => eval_array_comprehension(expr, indices, filter, env, eval),
        Expression::Tuple { elements, .. } => {
            eval_array_values(elements, env, eval).map(Value::Array)
        }
        Expression::FieldAccess {
            base,
            field,
            field_def_id,
            ..
        } => {
            let base_val = eval_expr_in_function(base, env, eval)?;
            if is_exact_single_record_output(base, *field_def_id, eval.ctx) {
                return Ok(base_val);
            }
            let record = base_val.as_record().ok_or_else(|| {
                EvalError::type_mismatch("Record", base_val.type_name(), eval.span)
            })?;
            record
                .get(field)
                .cloned()
                .ok_or_else(|| EvalError::unknown_variable(field, eval.span))
        }
    }
}

/// Whether one Flat field node is the exact output selector around a call that
/// returns one record value.
///
/// Flat keeps function results as output-owned values for DAE lowering, so a
/// source `f(...).member` may arrive as `f(...).result.member`. The constant
/// evaluator returns a single output directly. The selector may therefore be
/// erased only when the resolved call target and the selected output's `DefId`
/// agree and that output is declared as a record; rendered names prove none of
/// those facts.
pub(super) fn is_exact_single_record_output(
    base: &Expression,
    field: rumoca_core::DefId,
    ctx: &dyn EvalEnvironment,
) -> bool {
    let Expression::FunctionCall { name, .. } = base else {
        return false;
    };
    let Some(target) = name.target_def_id() else {
        return false;
    };
    let Some(function) = ctx.get_function(name.as_str()) else {
        return false;
    };
    function.def_id == Some(target)
        && matches!(function.outputs.as_slice(), [output]
            if output.def_id == Some(field)
                && output.type_class == Some(rumoca_core::ClassType::Record))
}

/// Evaluate a literal expression.
fn eval_literal(literal: &Literal) -> Result<Value, EvalError> {
    Ok(match literal {
        Literal::Real(v) => Value::Real(*v),
        Literal::Integer(v) => Value::Integer(*v),
        Literal::Boolean(v) => Value::Bool(*v),
        Literal::String(v) => Value::String(v.clone()),
    })
}

/// Evaluate a variable reference.
fn eval_var_ref(
    reference: &rumoca_core::Reference,
    subscripts: &[rumoca_core::Subscript],
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    let name = reference.as_str();
    if let Some((_, _, value)) = env
        .source_iterators
        .iter()
        .rev()
        .find(|(binder, spelling, _)| match binder {
            rumoca_core::IndexBinderProvenance::Source(id) => {
                reference.target_def_id() == Some(*id)
            }
            rumoca_core::IndexBinderProvenance::Generated => {
                reference.is_generated() && reference.as_str() == spelling
            }
        })
    {
        return apply_subscripts_flat(value, subscripts, env, eval);
    }
    if reference
        .target_def_id()
        .is_some_and(|id| env.source_iterator_declarations.contains(&id))
    {
        return Err(EvalError::unknown_variable(name, eval.span));
    }
    if let Some(val) = env.get(name) {
        if env.record_layouts.contains_key(name) {
            return env.complete_record(name, val, eval.span);
        }
        return apply_subscripts_flat(val, subscripts, env, eval);
    }
    // A value the environment supplies is indexed like a local one: `names[i]`
    // is one element of `names`, never the whole array.
    if let Some(val) = eval.ctx.get_reference_value(reference) {
        return apply_subscripts_flat(&val, subscripts, env, eval);
    }
    if let Some((type_name, literal)) = eval.ctx.reference_enum(reference) {
        return Ok(Value::Enum(type_name.clone(), literal.clone()));
    }
    // MLS 3.6 §12.2: a record component's fields are read through the joined
    // reference Flat renders, so `z.im` names the field `im` of the bound local
    // `z`.
    if let Some(value) = read_bound_field_path(reference, env, eval)? {
        return if subscripts.is_empty() {
            Ok(value)
        } else {
            apply_subscripts_flat(&value, subscripts, env, eval)
        };
    }
    // An enumeration literal is a registered value (`get_enum` above). A
    // qualified name that names no value is unknown: reading it as an
    // enumeration literal turned an unevaluated package constant
    // (`Medium.poly_rho`) into the enumeration value `Medium.poly_rho`.
    Err(EvalError::unknown_variable(name, eval.span))
}

/// Read a nested reference as a field path into a component bound in `env`.
///
/// The segmentation is [`rumoca_core::Reference::segments`], the reference's own
/// top-level split, so a dot inside an index expression stays inside its
/// segment.
///
/// `Ok(None)` means the reference does not start at a bound component, so the
/// caller may still read it as something else. Once the head *is* bound the
/// reference is settled here, and a segment this evaluator cannot follow —
/// a subscripted field, or a value it holds as something other than a record —
/// is reported as a form it has no rule for. That refusal leaves the value for
/// the runtime instead of inventing a value.
fn read_bound_field_path(
    reference: &rumoca_core::Reference,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Option<Value>, EvalError> {
    let segments = reference.segments();
    let Some((head, fields)) = segments.split_first() else {
        return Ok(None);
    };
    if fields.is_empty() {
        return Ok(None);
    }
    let Some(root) = env.get(head) else {
        return Ok(None);
    };
    let mut current = root.clone();
    for field in fields {
        current = current
            .as_record()
            .and_then(|record| record.get(*field))
            .cloned()
            .ok_or_else(|| EvalError::UnsupportedExpression {
                kind: format!(
                    "field `{field}` of a bound {} value",
                    current.type_name().to_lowercase()
                ),
                span: eval.span,
            })?;
    }
    Ok(Some(current))
}

/// Evaluate a binary expression.
fn eval_binary(
    op: &rumoca_core::OpBinary,
    lhs: &Expression,
    rhs: &Expression,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    let lhs_val = eval_expr_in_function(lhs, env, eval)?;
    if let Value::Bool(value) = &lhs_val
        && super::expr_eval::logical_value_determines_result(op, *value)
    {
        return Ok(Value::Bool(*value));
    }
    let rhs_val = eval_expr_in_function(rhs, env, eval)?;
    super::operators::eval_binary_op(op, &lhs_val, &rhs_val, eval.span)
}

/// Evaluate a unary expression.
fn eval_unary(
    op: &rumoca_core::OpUnary,
    rhs: &Expression,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    let rhs_val = eval_expr_in_function(rhs, env, eval)?;
    super::operators::eval_unary_op(op, &rhs_val, eval.span)
}

/// Evaluate a function call expression.
fn eval_fn_call_expr(
    name: &rumoca_core::Reference,
    args: &[Expression],
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    let arg_values: Vec<Value> = args
        .iter()
        .map(|a| eval_expr_in_function(a, env, eval))
        .collect::<Result<_, _>>()?;
    call_resolved(name, arg_values, eval)
}

/// Evaluate an array expression.
fn eval_array_values(
    elements: &[Expression],
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Vec<Value>, EvalError> {
    elements
        .iter()
        .map(|e| eval_expr_in_function(e, env, eval))
        .collect()
}

/// Evaluate a range expression inline.
fn eval_range_expr_inline(
    start: &Expression,
    step: &Option<Box<Expression>>,
    end: &Expression,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    let start_val = eval_expr_in_function(start, env, eval)?;
    let end_val = eval_expr_in_function(end, env, eval)?;
    let step_val = step
        .as_ref()
        .map(|s| eval_expr_in_function(s, env, eval))
        .transpose()?;
    eval_range_values(&start_val, step_val.as_ref(), &end_val, eval.span)
}

/// Evaluate an if expression.
fn eval_if_expr(
    branches: &[(Expression, Expression)],
    else_branch: &Expression,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    for (cond, then_expr) in branches {
        let cond_val = eval_expr_in_function(cond, env, eval)?;
        let is_true = cond_val
            .as_bool()
            .ok_or_else(|| EvalError::type_mismatch("Boolean", cond_val.type_name(), eval.span))?;
        if is_true {
            return eval_expr_in_function(then_expr, env, eval);
        }
    }
    eval_expr_in_function(else_branch, env, eval)
}

/// Evaluate an array index expression.
fn eval_array_index(
    base: &Expression,
    subscripts: &[Subscript],
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    // `x[j]` reaches here as an index into the plain reference `x`. It is read
    // where `x` is stored, as `eval_var_ref` reads `x` with its own subscripts:
    // evaluating `x` first copied the whole array for every element read, so a
    // loop over the array's elements was quadratic in its size. Only a name the
    // function itself holds is read this way; a scalar record is completed
    // before it is indexed, as before.
    if let Expression::VarRef {
        name,
        subscripts: base_subscripts,
        ..
    } = base
        && base_subscripts.is_empty()
        && env.get(name.as_str()).is_some()
        && !env.record_layouts.contains_key(name.as_str())
    {
        return eval_var_ref(name, subscripts, env, eval);
    }
    let base_val = eval_expr_in_function(base, env, eval)?;
    if subscripts.is_empty() {
        Ok(base_val)
    } else {
        apply_subscripts_flat(&base_val, subscripts, env, eval)
    }
}

/// Evaluate an array comprehension: `{expr for i in range if filter}`.
fn eval_array_comprehension(
    expr: &Expression,
    indices: &[ComprehensionIndex],
    filter: &Option<Box<Expression>>,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    if indices.is_empty() {
        // No indices means just evaluate the expression directly
        return eval_expr_in_function(expr, env, eval);
    }

    // We need a mutable copy of locals to bind loop variables
    let mut local_env = FunctionEnv {
        inputs: env.inputs.clone(),
        outputs: env.outputs.clone(),
        locals: env.locals.clone(),
        source_iterators: env.source_iterators.clone(),
        source_iterator_declarations: env.source_iterator_declarations.clone(),
        record_layouts: env.record_layouts.clone(),
        declared: env.declared.clone(),
    };

    local_env
        .source_iterator_declarations
        .extend(indices.iter().filter_map(|index| match index.binder {
            rumoca_core::IndexBinderProvenance::Source(id) => Some(id),
            rumoca_core::IndexBinderProvenance::Generated => None,
        }));
    eval_comprehension_recursive(expr, indices, filter, &mut local_env, eval)
}

/// Recursively evaluate nested comprehension indices.
fn eval_comprehension_recursive(
    expr: &Expression,
    indices: &[ComprehensionIndex],
    filter: &Option<Box<Expression>>,
    env: &mut FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    if indices.is_empty() {
        // Base case: all indices bound, check filter and evaluate expression
        if let Some(filter_expr) = filter {
            let filter_val = eval_expr_in_function(filter_expr, env, eval)?;
            let passes = filter_val.as_bool().ok_or_else(|| {
                EvalError::type_mismatch("Boolean", filter_val.type_name(), eval.span)
            })?;
            if !passes {
                // Filter fails, return empty marker (will be filtered out)
                return Ok(Value::Array(vec![]));
            }
        }
        return eval_expr_in_function(expr, env, eval);
    }

    let (index, remaining) = indices
        .split_last()
        .expect("nonempty indices handled above");
    let var_name = index.name.to_string();
    let range_values = eval_range_expr(&index.range, env, eval)?;

    let mut results = Vec::new();

    // Save original value if it exists
    let source_depth = env.source_iterators.len();

    for val in range_values {
        env.source_iterators
            .push((index.binder, var_name.clone(), val));

        let result = eval_comprehension_recursive(expr, remaining, filter, env, eval);
        env.source_iterators.truncate(source_depth);
        let result = result?;

        // Handle filtered results (empty arrays indicate filtered-out elements)
        match &result {
            Value::Array(arr) if arr.is_empty() && filter.is_some() && remaining.is_empty() => {
                // Element was filtered out, skip it
            }
            _ => {
                results.push(result);
            }
        }
    }

    Ok(Value::Array(results))
}

/// Call the function `call` names: the one instantiation resolved it to
/// (MLS 3.7 §5.3) when there is one, otherwise by its name.
fn call_resolved(
    call: &rumoca_core::Reference,
    args: Vec<Value>,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    if let Some(func) = eval.ctx.resolved_function(call) {
        return eval_function(func, args, eval.ctx, eval.limits, eval.depth + 1, eval.span);
    }
    let name = call.as_str();
    if call.resolved_function().is_some() && super::is_builtin(name) {
        return Err(super::builtins::unheld_resolved_call(name, eval.span));
    }
    call_function(name, args, eval)
}

/// Call a function (builtin or user-defined).
fn call_function(name: &str, args: Vec<Value>, eval: &EvalState<'_>) -> Result<Value, EvalError> {
    if super::is_builtin(name) {
        return super::builtins::eval_builtin_within(
            name,
            &args,
            eval.span,
            eval.limits.max_iterations,
        );
    }
    if let Some(func) = eval.ctx.get_function(name) {
        // Impure/external refusal lives in eval_function_with_call_args, the
        // one entrance every call path shares.
        return eval_function(func, args, eval.ctx, eval.limits, eval.depth + 1, eval.span);
    }
    Err(EvalError::not_constant(
        format!("unknown function: {}", name),
        eval.span,
    ))
}

/// Evaluate a range expression to a vector of values.
fn eval_range_expr(
    expr: &Expression,
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Vec<Value>, EvalError> {
    match expr {
        Expression::Range {
            start, step, end, ..
        } => {
            let start_val = eval_expr_in_function(start, env, eval)?;
            let end_val = eval_expr_in_function(end, env, eval)?;
            let step_val = step
                .as_ref()
                .map(|s| eval_expr_in_function(s, env, eval))
                .transpose()?;
            let result = eval_range_values(&start_val, step_val.as_ref(), &end_val, eval.span)?;
            match result {
                Value::Array(arr) => Ok(arr),
                _ => Err(EvalError::type_mismatch(
                    "Array",
                    result.type_name(),
                    eval.span,
                )),
            }
        }
        _ => {
            let val = eval_expr_in_function(expr, env, eval)?;
            match val {
                Value::Array(arr) => Ok(arr),
                _ => Err(EvalError::type_mismatch(
                    "Array or Range",
                    val.type_name(),
                    eval.span,
                )),
            }
        }
    }
}

/// Evaluate range values to an array.
fn eval_range_values(
    start: &Value,
    step: Option<&Value>,
    end: &Value,
    span: Span,
) -> Result<Value, EvalError> {
    // Integer range
    if let (Some(s), Some(e)) = (start.as_integer(), end.as_integer()) {
        let step_int = match step {
            Some(v) => v
                .as_integer()
                .ok_or_else(|| EvalError::type_mismatch("Integer", v.type_name(), span))?,
            None => 1,
        };

        if step_int == 0 {
            return Err(EvalError::range_error("step cannot be zero", span));
        }

        return Ok(Value::Array(super::range_eval::collect_int_range(
            s, e, step_int,
        )));
    }

    // Real range
    let s = start
        .to_real()
        .ok_or_else(|| EvalError::type_mismatch("numeric", start.type_name(), span))?;
    let e = end
        .to_real()
        .ok_or_else(|| EvalError::type_mismatch("numeric", end.type_name(), span))?;
    let step_f = match step {
        Some(v) => v
            .to_real()
            .ok_or_else(|| EvalError::type_mismatch("numeric", v.type_name(), span))?,
        None => 1.0,
    };

    if step_f == 0.0 {
        return Err(EvalError::range_error("step cannot be zero", span));
    }
    if !s.is_finite() || !e.is_finite() || !step_f.is_finite() {
        return Err(EvalError::range_error(
            "range bounds and step must be finite",
            span,
        ));
    }

    super::range_eval::collect_real_range(s, e, step_f, span).map(Value::Array)
}

/// Convert a ComponentReference to a simple name string.
fn component_ref_to_name(cr: &ComponentReference) -> String {
    cr.parts()
        .iter()
        .map(|p| p.ident.to_string())
        .collect::<Vec<_>>()
        .join(".")
}

/// Parse subscripted assignment: x[i], x[i,j], x[1:n] -> (base_name, subscripts)
fn parse_subscripted_assignment(comp: &ComponentReference) -> Option<(String, Vec<Subscript>)> {
    if comp.parts().len() != 1 {
        return None;
    }
    let part = &comp.parts()[0];
    if part.subs.is_empty() {
        return None;
    }
    Some((part.ident.to_string(), part.subs.clone()))
}

/// Expression subscripts may evaluate to scalar or vector indices (MLS §10.5).
fn has_nonliteral_subscript(subscripts: &[Subscript]) -> bool {
    subscripts.iter().any(|s| match s {
        Subscript::Expr { .. } => true,
        Subscript::Colon { .. } => true,
        Subscript::Index { .. } => false,
    })
}

/// MLS 3.6 §10.6.13: an Integer value written into a Real component is
/// converted to Real.
///
/// The declared element type is carried by the value already in the slot, which
/// the declaration's shaped default established. Without this,
/// `orientation[1] := 0` left an `Integer` inside a declared `Real[2]`, and the
/// mixed array compared unequal to the all-Real value the same function
/// produces on its other branch.
fn coerce_to_declared(slot: &Value, value: Value) -> Value {
    match (slot, value) {
        (Value::Real(_), Value::Integer(written)) => Value::Real(written as f64),
        (Value::Array(slots), Value::Array(written)) if slots.len() == written.len() => {
            Value::Array(
                slots
                    .iter()
                    .zip(written)
                    .map(|(slot, written)| coerce_to_declared(slot, written))
                    .collect(),
            )
        }
        (_, value) => value,
    }
}

/// Assign to an array element, writing into the stored array in place.
///
/// Copying the whole array to change one element made a loop over an array's
/// elements quadratic in its size. Only the written element is converted to the
/// declared type: every other element already was, when it was stored.
fn assign_array_element(
    env: &mut FunctionEnv,
    base_name: &str,
    indices: &[i64],
    value: Value,
    eval: &EvalState<'_>,
) -> Result<(), EvalError> {
    let declared = env.declared.get(base_name).copied();
    let slot = match env.outputs.get_mut(base_name) {
        Some(slot) => slot,
        None => match env.locals.get_mut(base_name) {
            Some(slot) => slot,
            None if env.inputs.contains_key(base_name) => {
                return Err(EvalError::function_error(
                    format!("cannot assign to array: {}", base_name),
                    eval.span,
                ));
            }
            None => return Err(EvalError::unknown_variable(base_name, eval.span)),
        },
    };
    set_array_element(slot, indices, value, declared, eval.span)
}

/// Evaluate the element indices of an assignment target.
///
/// A literal `Subscript::Index` is as much an element index as an evaluated
/// expression is; reading only the expression form dropped `y[1] := …`
/// entirely, so the whole subscript list was empty and the target degraded to
/// the whole component.
fn eval_subscript_indices(
    subscripts: &[Subscript],
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Vec<i64>, EvalError> {
    subscripts
        .iter()
        .map(|subscript| match subscript {
            Subscript::Index { value, .. } => Ok(*value),
            Subscript::Expr { expr, .. } => {
                let value = eval_expr_in_function(expr, env, eval)?;
                value.as_integer().ok_or_else(|| {
                    EvalError::type_mismatch("Integer", value.type_name(), eval.span)
                })
            }
            Subscript::Colon { .. } => Err(EvalError::function_error(
                "whole-dimension assignment target mixed with element indices",
                eval.span,
            )),
        })
        .collect()
}

/// Write `value` into the element `indices` of the (possibly nested) array
/// `slot`, converted to `declared` when that is the declaration's type.
fn set_array_element(
    slot: &mut Value,
    indices: &[i64],
    value: Value,
    declared: Option<DeclaredScalar>,
    span: Span,
) -> Result<(), EvalError> {
    let Some((&index, rest)) = indices.split_first() else {
        *slot = match declared {
            Some(declared) => declared.convert(value, span)?,
            None => value,
        };
        return Ok(());
    };
    let type_name = slot.type_name();
    let vec = slot
        .as_array_mut()
        .ok_or_else(|| EvalError::type_mismatch("Array", type_name, span))?;
    let size = vec.len();
    let cell = usize::try_from(index)
        .ok()
        .filter(|idx| (1..=size).contains(idx))
        .and_then(|idx| vec.get_mut(idx - 1))
        .ok_or(EvalError::IndexOutOfBounds { index, size, span })?;
    if rest.is_empty() {
        // MLS §10.6.13 again: the slot carries the declared element type.
        let value = coerce_to_declared(cell, value);
        *cell = match declared {
            Some(declared) => declared.convert(value, span)?,
            None => value,
        };
        Ok(())
    } else {
        set_array_element(cell, rest, value, declared, span)
    }
}

/// Apply Flat subscripts using the function's local evaluation environment.
fn apply_subscripts_flat(
    value: &Value,
    subs: &[Subscript],
    env: &FunctionEnv,
    eval: &EvalState<'_>,
) -> Result<Value, EvalError> {
    super::subscripts::apply_subscripts(
        value,
        subs,
        |expr| eval_expr_in_function(expr, env, eval),
        eval.span,
    )
}

mod foreign_reads;
#[cfg(test)]
mod tests;
