//! Structural integer evaluation against a flat model.
//!
//! This module evaluates structural integer uses, including model array
//! dimensions, model for-equation bounds and checked static when coordinates.
//! It resolves these translation-time expressions to an `i64` by following
//! parameter/constant bindings recorded in `flat::Model` (MLS §4.5, §10.1).

use rumoca_ir_flat as flat;

#[cfg(test)]
mod tests;

/// Maximum binding-chain depth followed while resolving a structural value.
const MAX_EVAL_DEPTH: u8 = 8;

/// Recursively evaluate a flat expression to an integer value.
///
/// Uses the shared constant interpreter with parameter/constant values and
/// fixed shape metadata. Only an exact Integer result is admitted; Real
/// arithmetic requires an explicit language conversion such as `integer`.
pub fn try_eval_flat_expr_i64(
    expr: &rumoca_core::Expression,
    flat: &flat::Model,
    depth: u8,
) -> Option<i64> {
    if let rumoca_core::Expression::Literal {
        value: rumoca_core::Literal::Integer(value),
        ..
    } = expr
    {
        return Some(*value);
    }
    if depth > MAX_EVAL_DEPTH {
        return None;
    }
    let environment = StructuralBindings {
        flat,
        depth,
        memo: None,
    };
    match crate::constant::eval_expr(expr, &environment).ok()? {
        crate::constant::Value::Integer(value) => Some(value),
        _ => None,
    }
}

struct StructuralBindings<'a> {
    flat: &'a flat::Model,
    depth: u8,
    memo: Option<&'a Memo>,
}

/// Binding values already evaluated, one cell per flat variable, so a binding
/// read by many others (`w[i]` reading `wall[i]` for each `i`) is evaluated
/// once and borrowed afterwards.
///
/// A value is stored with the binding-chain depth it needed, and a lookup
/// returns it only where that chain still fits under [`MAX_EVAL_DEPTH`], so
/// the outcome of every lookup is the same as evaluating it afresh. A result
/// that met the depth limit or a cycle is not stored.
struct Memo {
    cells: Vec<std::cell::OnceCell<Memoized>>,
    in_progress: std::cell::RefCell<rustc_hash::FxHashSet<usize>>,
    /// Whether the evaluation now running met the depth limit or a cycle.
    limit_met: std::cell::Cell<bool>,
    /// Deepest binding chain below the evaluation now running.
    chain: std::cell::Cell<u8>,
}

enum Memoized {
    /// The value and the length of the binding chain it read, itself included.
    Value(crate::constant::Value, u8),
    /// Not structurally constant at any depth.
    Never,
}

impl Memo {
    fn new(flat: &flat::Model) -> Self {
        Self {
            cells: (0..flat.variables.len())
                .map(|_| std::cell::OnceCell::new())
                .collect(),
            in_progress: Default::default(),
            limit_met: std::cell::Cell::new(false),
            chain: std::cell::Cell::new(0),
        }
    }

    fn note_chain(&self, length: u8) {
        self.chain.set(self.chain.get().max(length));
    }
}

fn structurally_eligible(variable: &flat::Variable) -> bool {
    matches!(
        variable.variability,
        rumoca_core::Variability::Constant(_) | rumoca_core::Variability::Parameter(_)
    ) && !variable.evaluate_refused
        && variable.fixed_uniform() != Some(false)
}

impl<'a> StructuralBindings<'a> {
    fn deeper(&self) -> Self {
        Self {
            flat: self.flat,
            depth: self.depth + 1,
            memo: self.memo,
        }
    }

    fn value(&self, variable: &flat::Variable) -> Option<crate::constant::Value> {
        if self.depth >= MAX_EVAL_DEPTH || !structurally_eligible(variable) {
            return None;
        }
        let binding = variable.binding.as_ref()?;
        crate::constant::eval_expr_with_span(binding, &self.deeper(), variable.source_span).ok()
    }

    /// The value of the variable at `index`, borrowed from the memo; the
    /// same outcome as [`Self::value`].
    fn memoized(
        &self,
        memo: &'a Memo,
        index: usize,
    ) -> Option<std::borrow::Cow<'a, crate::constant::Value>> {
        let (_, variable) = self.flat.variables.get_index(index)?;
        if !structurally_eligible(variable) {
            return None;
        }
        let binding = variable.binding.as_ref()?;
        if let Some(stored) = memo.cells[index].get() {
            return self.admit(memo, stored).map(std::borrow::Cow::Borrowed);
        }
        if self.depth >= MAX_EVAL_DEPTH || memo.in_progress.borrow().contains(&index) {
            memo.limit_met.set(true);
            return None;
        }
        memo.in_progress.borrow_mut().insert(index);
        let outer_limit = memo.limit_met.replace(false);
        let outer_chain = memo.chain.replace(0);
        let result =
            crate::constant::eval_expr_with_span(binding, &self.deeper(), variable.source_span);
        let limit_met = memo.limit_met.get();
        let length = memo.chain.get() + 1;
        memo.in_progress.borrow_mut().remove(&index);
        memo.limit_met.set(outer_limit || limit_met);
        memo.chain.set(outer_chain);
        if limit_met {
            // Not stored: a shallower start could take another path.
            memo.note_chain(length);
            return result.ok().map(std::borrow::Cow::Owned);
        }
        let stored = memo.cells[index].get_or_init(|| match result {
            Ok(value) => Memoized::Value(value, length),
            Err(_) => Memoized::Never,
        });
        self.admit(memo, stored).map(std::borrow::Cow::Borrowed)
    }

    fn admit(&self, memo: &Memo, stored: &'a Memoized) -> Option<&'a crate::constant::Value> {
        match stored {
            Memoized::Never => None,
            Memoized::Value(value, length) if self.depth + length <= MAX_EVAL_DEPTH => {
                memo.note_chain(*length);
                Some(value)
            }
            Memoized::Value(..) => {
                memo.limit_met.set(true);
                None
            }
        }
    }

    fn lookup(
        &self,
        name: &rumoca_core::VarName,
    ) -> Option<std::borrow::Cow<'a, crate::constant::Value>> {
        match self.memo {
            Some(memo) => self.memoized(memo, self.flat.variables.get_index_of(name)?),
            None => self
                .value(self.flat.variables.get(name)?)
                .map(std::borrow::Cow::Owned),
        }
    }
}

impl crate::constant::EvalEnvironment for StructuralBindings<'_> {
    fn call_result(&self, id: rumoca_core::CallResultId) -> Option<&rumoca_core::Expression> {
        rumoca_core::CallResultTable::call_result(&self.flat.call_results, id)
    }

    fn get_value(&self, name: &str) -> Option<std::borrow::Cow<'_, crate::constant::Value>> {
        self.lookup(&rumoca_core::VarName::new(name))
    }

    fn get_reference_value(
        &self,
        name: &rumoca_core::Reference,
    ) -> Option<std::borrow::Cow<'_, crate::constant::Value>> {
        let variable = self.flat.variables.get(name.var_name())?;
        if name
            .instance_id()
            .is_some_and(|identity| !names_variable(self.flat, identity, variable))
        {
            return None;
        }
        self.lookup(name.var_name())
    }

    fn get_enum(&self, _name: &str) -> Option<&(String, String)> {
        None
    }

    fn get_function(&self, name: &str) -> Option<&rumoca_core::Function> {
        self.flat.functions.get(&rumoca_core::VarName::new(name))
    }

    fn get_array_dimensions(&self, name: &str) -> Option<&[i64]> {
        self.flat
            .variables
            .get(&rumoca_core::VarName::new(name))
            .map(|variable| variable.dims.as_slice())
    }

    fn deferred_parameter(&self, _name: &str) -> Option<crate::constant::DeferredParameterSource> {
        None
    }
}

/// The Real value of a translation-time flat expression, such as a declared
/// `min` or `max` attribute written over parameters (MLS 3.7 §4.8), by the
/// same parameter/constant bindings as [`try_eval_flat_expr_i64`]. An Integer
/// result converts to Real; any other value, or a binding chain that reaches a
/// parameter without an evaluable binding, gives `None`.
pub fn try_eval_flat_expr_f64(
    expr: &rumoca_core::Expression,
    flat: &flat::Model,
    depth: u8,
) -> Option<f64> {
    if depth > MAX_EVAL_DEPTH {
        return None;
    }
    let environment = StructuralBindings {
        flat,
        depth,
        memo: None,
    };
    match crate::constant::eval_expr(expr, &environment).ok()? {
        crate::constant::Value::Real(value) => Some(value),
        crate::constant::Value::Integer(value) => Some(value as f64),
        _ => None,
    }
}

/// Whether a reference carrying `identity` names `variable`. A reference is
/// stamped either with the occurrence it names or with the class occurrence
/// it was written in (its instance scope, as for a binding or an attribute
/// modifier, MLS 3.7 §7.2). A scope names the variable when it is the class
/// occurrence that declares it; any other scope is a different occurrence.
fn names_variable(
    flat: &flat::Model,
    identity: rumoca_core::InstanceId,
    variable: &flat::Variable,
) -> bool {
    identity == variable.instance_id
        || flat
            .instance_relations
            .get(&variable.instance_id)
            .and_then(|relation| relation.owner)
            == Some(identity)
}

/// Evaluate `size(array, dim)` from literal array shape or variable dimensions.
pub fn eval_size_call_i64(
    array_arg: &rumoca_core::Expression,
    dim_arg: &rumoca_core::Expression,
    flat: &flat::Model,
    depth: u8,
) -> Option<i64> {
    let span = array_arg.span().or_else(|| dim_arg.span())?;
    try_eval_flat_expr_i64(
        &rumoca_core::Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Size,
            args: vec![array_arg.clone(), dim_arg.clone()],
            span,
        },
        flat,
        depth,
    )
}

/// Structural integer value of a flat variable that is a `constant` or
/// `parameter` with a compile-time-known binding.
///
/// Returns `None` for continuous/discrete variables, for parameters without a
/// binding, for bindings that are not structurally constant, and, without
/// evaluating its binding, for a variable declared other than Integer. Per
/// MLS §4.5 only such values may legally appear in a subscript that has to be
/// folded at compile time.
pub fn structural_integer_value(var: &flat::Variable, flat: &flat::Model) -> Option<i64> {
    if declared_non_integer(var, flat) {
        return None;
    }
    match (StructuralBindings {
        flat,
        depth: 0,
        memo: None,
    })
    .value(var)?
    {
        crate::constant::Value::Integer(value) => Some(value),
        _ => None,
    }
}

/// Whether `var`'s resolved effective type is known and is not Integer, so
/// its binding need not be evaluated to learn it holds no Integer value or
/// vector (a Real table, or a Boolean test result bound to a whole test run,
/// for example). An unresolved type decides nothing.
fn declared_non_integer(var: &flat::Variable, flat: &flat::Model) -> bool {
    flat.effective_types
        .get(&var.type_id)
        .is_some_and(|effective| effective.canonical_type() != flat.predefined_types.integer)
}

/// The elements of a one-dimensional Integer `constant`/`parameter` whose
/// binding is structurally constant, under the same rules as
/// [`structural_integer_value`]: `final parameter Integer idx[:] = f(m)` with
/// `f` and `m` evaluable at translation. `None` for any other variable, and for
/// a binding with a non-Integer element.
pub fn structural_integer_vector(var: &flat::Variable, flat: &flat::Model) -> Option<Vec<i64>> {
    if var.dims.len() != 1 || declared_non_integer(var, flat) {
        return None;
    }
    match (StructuralBindings {
        flat,
        depth: 0,
        memo: None,
    })
    .value(var)?
    {
        crate::constant::Value::Array(items) => items
            .iter()
            .map(|item| match item {
                crate::constant::Value::Integer(value) => Some(*value),
                _ => None,
            })
            .collect(),
        _ => None,
    }
}

/// [`structural_integer_value`] and [`structural_integer_vector`] for many
/// variables of one model, each binding evaluated at most once across all of
/// them. A pass that asks about every variable uses this: asked afresh, a
/// binding read by `n` others (`w[i] = f(wall[i])` for each `i`) is evaluated
/// `n` times.
pub struct StructuralValues<'a> {
    flat: &'a flat::Model,
    memo: Memo,
}

impl<'a> StructuralValues<'a> {
    pub fn new(flat: &'a flat::Model) -> Self {
        Self {
            flat,
            memo: Memo::new(flat),
        }
    }

    fn value(
        &self,
        name: &rumoca_core::VarName,
    ) -> Option<std::borrow::Cow<'_, crate::constant::Value>> {
        StructuralBindings {
            flat: self.flat,
            depth: 0,
            memo: Some(&self.memo),
        }
        .lookup(name)
    }

    /// The same as [`structural_integer_value`] for the variable `name`.
    pub fn integer_value(&self, name: &rumoca_core::VarName) -> Option<i64> {
        if self
            .flat
            .variables
            .get(name)
            .is_some_and(|var| declared_non_integer(var, self.flat))
        {
            return None;
        }
        match self.value(name)?.as_ref() {
            crate::constant::Value::Integer(value) => Some(*value),
            _ => None,
        }
    }

    /// The same as [`structural_integer_vector`] for the variable `name`.
    pub fn integer_vector(&self, name: &rumoca_core::VarName) -> Option<Vec<i64>> {
        let var = self.flat.variables.get(name)?;
        if var.dims.len() != 1 || declared_non_integer(var, self.flat) {
            return None;
        }
        match self.value(name)?.as_ref() {
            crate::constant::Value::Array(items) => items
                .iter()
                .map(|item| match item {
                    crate::constant::Value::Integer(value) => Some(*value),
                    _ => None,
                })
                .collect(),
            _ => None,
        }
    }
}
