//! Evaluation context: parameter/enum/function tables and scoped name lookup.

use indexmap::IndexMap;
use rumoca_core::{ComponentPath, EvalLookup, InstanceId, scoped_component_path_candidates};
use rustc_hash::FxBuildHasher;
use std::borrow::Cow;
use std::hash::BuildHasher;

use super::errors::DeferredParameterSource;
use super::value::Value;
use super::{EvalIndexMap, Function, VarName};

#[cfg(test)]
thread_local! {
    static PARAMETER_INSERTIONS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Evaluation context providing variable/parameter values.
#[derive(Clone, Debug)]
pub struct EvalContext {
    /// Parameter values by name (e.g., "component.subcomponent.param" -> value)
    pub parameters: EvalIndexMap<Value>,

    /// Enum values: "TypeName.LiteralName" -> (TypeName, LiteralName)
    pub enum_literals: EvalIndexMap<(String, String)>,

    /// User-defined function definitions for constant evaluation (MLS §12).
    pub functions: EvalIndexMap<Function>,

    /// Known array dimensions when the array's element values are unavailable.
    ///
    /// This lets the shared evaluator handle `size`/`ndims` without allocating
    /// placeholder arrays or dropping multidimensional shape metadata.
    array_dimensions: EvalIndexMap<Vec<i64>>,

    /// Values of declarations whose exact occurrence identity is known.
    ///
    /// This is the identity-keyed inventory: a caller that holds the
    /// [`InstanceId`] of the declaration it evaluated registers the value here,
    /// and every decision about that declaration is then a lookup on the
    /// identity itself rather than on a rendered name that two occurrences of
    /// the same declaration would share.
    values_by_instance: IndexMap<InstanceId, Value, FxBuildHasher>,

    /// Declared `fixed = false` parameters the initialization system settles.
    ///
    /// These names are *declared* and resolve fine; what they lack is a
    /// translation-time number. Keeping them apart from the value table lets a
    /// failed lookup report the construct (MLS §8.6 deferred parameter) instead
    /// of reporting the name as unknown.
    deferred_parameters: EvalIndexMap<DeferredParameterSource>,

    /// Lexical instance scope used for modification-binding lookup.
    lookup_scope: Option<ComponentPath>,

    /// The model's predefined scalar type identities, which tell a
    /// declaration's value type apart (see [`super::DeclaredScalar`]).
    predefined_types: Option<rumoca_ir_flat::PredefinedTypeIds>,
    /// Every name is relative to `lookup_scope`, composite ones included.
    relative_names: bool,

    /// The model's shared record-returning calls (MLS §7.2.3), read through
    /// [`EvalEnvironment::call_result`](super::EvalEnvironment::call_result).
    call_results: std::sync::Arc<[rumoca_core::Expression]>,
}

impl Default for EvalContext {
    fn default() -> Self {
        Self::new()
    }
}

impl EvalContext {
    /// Create an empty evaluation context.
    pub fn new() -> Self {
        Self::with_capacity(0, 0, 0)
    }

    /// Create an evaluation context sized for the expected contents.
    pub fn with_capacity(parameters: usize, enum_literals: usize, functions: usize) -> Self {
        Self {
            parameters: IndexMap::with_capacity_and_hasher(parameters, FxBuildHasher),
            enum_literals: IndexMap::with_capacity_and_hasher(enum_literals, FxBuildHasher),
            functions: IndexMap::with_capacity_and_hasher(functions, FxBuildHasher),
            array_dimensions: IndexMap::with_capacity_and_hasher(parameters, FxBuildHasher),
            values_by_instance: IndexMap::with_capacity_and_hasher(parameters, FxBuildHasher),
            deferred_parameters: IndexMap::with_capacity_and_hasher(0, FxBuildHasher),
            lookup_scope: None,
            predefined_types: None,
            relative_names: false,
            call_results: std::sync::Arc::default(),
        }
    }

    /// Give this context the model's shared calls, so a field read of one
    /// (`FieldAccess` over `CallResult`) evaluates its call.
    pub fn set_call_results(&mut self, calls: &rumoca_ir_flat::CallResults) {
        self.call_results = calls.iter().map(|(_, entry)| entry.call.clone()).collect();
    }

    /// The shared call stored under `id`, if this context holds it.
    pub fn call_result(&self, id: rumoca_core::CallResultId) -> Option<&rumoca_core::Expression> {
        self.call_results.get(id.index())
    }

    /// Record the model's predefined scalar type identities, so a value stored
    /// in a declaration takes the declared type.
    pub fn set_predefined_types(&mut self, predefined: rumoca_ir_flat::PredefinedTypeIds) {
        self.predefined_types = Some(predefined);
    }

    /// The model's predefined scalar type identities, when recorded.
    pub fn predefined_types(&self) -> Option<rumoca_ir_flat::PredefinedTypeIds> {
        self.predefined_types
    }

    /// Add a function definition for constant evaluation.
    pub fn add_function(&mut self, func: Function) {
        let full_name = func.name.to_string();
        // Add with full name
        self.functions.insert(full_name.clone(), func.clone());
        // Also add with short name (last component) for function body lookups
        // This enables recursive calls inside function bodies that use unqualified names
        let short_name = func.name.last_segment().to_string();
        if short_name != full_name && !self.functions.contains_key(&short_name) {
            let mut short_func = func;
            short_func.name = VarName::new(&short_name);
            self.functions.insert(short_name, short_func);
        }
    }

    /// Add a parameter value.
    pub fn add_parameter(&mut self, name: impl Into<String>, value: Value) {
        #[cfg(test)]
        PARAMETER_INSERTIONS.with(|count| count.set(count.get() + 1));
        self.parameters.insert(name.into(), value);
    }

    #[cfg(test)]
    pub(crate) fn parameter_insertions() -> usize {
        PARAMETER_INSERTIONS.get()
    }

    /// Drop the value bound to `name`, if any.
    ///
    /// A caller that rebinds a name to a scope where the value is *not* known —
    /// a function formal shadowing an enclosing model coordinate of the same
    /// flat name — must remove the inherited value rather than leave it
    /// readable, or the inner scope would fold an outer coordinate's value.
    pub fn remove_parameter(&mut self, name: &str) {
        self.parameters.shift_remove(name);
    }

    /// Remove the value bound to `name` and return it with its position among
    /// the parameters, so [`Self::restore_parameter`] can put it back where it
    /// was.
    pub fn take_parameter(&mut self, name: &str) -> Option<(usize, Value)> {
        self.parameters
            .shift_remove_full(name)
            .map(|(position, _, value)| (position, value))
    }

    /// Put back a value [`Self::take_parameter`] removed from `position`. The
    /// parameters must be those it left, so every position is as it was.
    pub fn restore_parameter(&mut self, position: usize, name: String, value: Value) {
        self.parameters.shift_insert(position, name, value);
    }

    /// Record that `name` is a declared parameter the initialization system
    /// determines, so a failed value lookup can name that construct.
    pub fn add_deferred_parameter(
        &mut self,
        name: impl Into<String>,
        source: DeferredParameterSource,
    ) {
        self.deferred_parameters.insert(name.into(), source);
    }

    /// What settles `name`, when it is a declared but translation-time
    /// valueless parameter.
    pub fn deferred_parameter(&self, name: &str) -> Option<DeferredParameterSource> {
        self.lookup_value(&self.deferred_parameters, name).copied()
    }

    /// Add shape metadata without materializing placeholder element values.
    pub fn add_array_dimensions(&mut self, name: impl Into<String>, dims: Vec<i64>) {
        self.array_dimensions.insert(name.into(), dims);
    }

    /// Record the value of the declaration occurrence `instance_id`.
    ///
    /// `name` is the rendered key the expression evaluator resolves references
    /// through; `instance_id` is the exact identity every *decision* about the
    /// declaration is keyed on.
    pub fn add_instance_parameter(
        &mut self,
        instance_id: InstanceId,
        name: impl Into<String>,
        value: Value,
    ) {
        self.values_by_instance.insert(instance_id, value.clone());
        self.parameters.insert(name.into(), value);
    }

    /// Value of one declaration occurrence, keyed on its exact identity.
    pub fn instance_value(&self, instance_id: InstanceId) -> Option<&Value> {
        self.values_by_instance.get(&instance_id)
    }

    /// Set the lexical scope used for unqualified parameter references.
    pub fn set_lookup_scope(&mut self, scope: Option<ComponentPath>) {
        self.lookup_scope = scope;
    }

    /// Read every name as written in `lookup_scope`'s class, such as a
    /// declared dimension: `Medium.nX` then names that scope's `Medium`
    /// before any other (MLS §5.3).
    pub fn set_relative_names(&mut self, relative_names: bool) {
        self.relative_names = relative_names;
    }

    /// Look up a variable/parameter by name.
    pub fn get(&self, name: &str) -> Option<&Value> {
        self.lookup_value(&self.parameters, name)
    }

    /// Look up an enum literal by qualified name.
    pub fn get_enum(&self, name: &str) -> Option<&(String, String)> {
        self.lookup_value(&self.enum_literals, name)
    }

    pub(super) fn get_array_dimensions(&self, name: &str) -> Option<&[i64]> {
        self.lookup_value(&self.array_dimensions, name)
            .map(Vec::as_slice)
    }

    fn lookup_value<'a, T>(&'a self, values: &'a EvalIndexMap<T>, name: &str) -> Option<&'a T> {
        self.lookup(name, |candidate| values.get(candidate))
    }

    /// Apply the shared scope order to an inventory without copying its entries.
    pub(crate) fn lookup<T>(&self, name: &str, get: impl Fn(&str) -> Option<T>) -> Option<T> {
        let name_path = ComponentPath::from_flat_path(name);
        if (name_path.len() == 1 || self.relative_names)
            && let Some(scope) = self.lookup_scope.as_ref()
            && let Some(value) = lookup_scoped_with(&get, name, &scope.to_flat_string())
        {
            return Some(value);
        }
        if let Some(value) = get(name) {
            return Some(value);
        }
        if let Some(scope) = self.lookup_scope.as_ref()
            && let Some(value) = lookup_scoped_with(&get, name, &scope.to_flat_string())
        {
            return Some(value);
        }
        None
    }
}

fn lookup_scoped<'a, T, S>(
    map: &'a IndexMap<String, T, S>,
    name: &str,
    scope: &str,
) -> Option<&'a T>
where
    S: BuildHasher,
{
    lookup_scoped_with(&|candidate| map.get(candidate), name, scope)
}

fn lookup_scoped_with<T>(get: &impl Fn(&str) -> Option<T>, name: &str, scope: &str) -> Option<T> {
    let name_path = ComponentPath::from_flat_path(name);
    let scope_path = ComponentPath::from_flat_path(scope);
    for candidate in scoped_component_path_candidates(&name_path, &scope_path) {
        if let Some(value) = get(&candidate) {
            return Some(value);
        }
    }
    None
}

impl EvalLookup for EvalContext {
    fn lookup_integer(&self, name: &str, scope: &str) -> Option<i64> {
        lookup_scoped(&self.parameters, name, scope).and_then(Value::as_integer)
    }

    fn lookup_real(&self, name: &str, scope: &str) -> Option<f64> {
        lookup_scoped(&self.parameters, name, scope).and_then(Value::to_real)
    }

    fn lookup_boolean(&self, name: &str, scope: &str) -> Option<bool> {
        lookup_scoped(&self.parameters, name, scope).and_then(Value::as_bool)
    }

    fn lookup_enum<'a>(&'a self, name: &str, scope: &str) -> Option<Cow<'a, str>> {
        if let Some((type_name, literal)) = lookup_scoped(&self.enum_literals, name, scope) {
            return Some(Cow::Owned(format!("{type_name}.{literal}")));
        }
        lookup_scoped(&self.parameters, name, scope)
            .and_then(Value::as_enum)
            .map(|(type_name, literal)| Cow::Owned(format!("{type_name}.{literal}")))
    }
}
