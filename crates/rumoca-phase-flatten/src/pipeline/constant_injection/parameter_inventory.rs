//! The evaluated parameter values the flatten context holds, owned by one type.
//!
//! Every compile-time value Flatten learns about a parameter or constant lives
//! here, by kind: integers, reals, booleans, enumeration literals, array
//! dimensions, and String or array values (MLS §10.1). The maps are private,
//! so every read and every write goes through this type. That is the point
//! where evaluation can see what a binding reads, which it needs in order to
//! evaluate each binding once instead of re-running every binding until
//! nothing changes.

use rumoca_eval_flat::constant::Value;
use rustc_hash::FxHashMap;

#[derive(Debug, Clone, Default)]
pub(crate) struct ParameterInventory {
    /// Integer values (name -> value), read by for-equation ranges and
    /// dimensions (MLS §8.3.3, §10.1).
    integers: FxHashMap<String, i64>,
    /// Real values (name -> value).
    reals: FxHashMap<String, f64>,
    /// Boolean values (name -> value).
    booleans: FxHashMap<String, bool>,
    /// Enumeration values (name -> qualified enumeration literal).
    enumerations: FxHashMap<String, String>,
    /// Array dimensions (name -> dims), read by `size()` (MLS §10.3.1).
    dimensions: FxHashMap<String, Vec<i64>>,
    /// String and array values (MLS §10.1): a dimension or a function result
    /// shape reads them whole or by element.
    aggregates: FxHashMap<String, Value>,
}

impl ParameterInventory {
    pub(crate) fn integers(&self) -> &FxHashMap<String, i64> {
        &self.integers
    }

    pub(crate) fn integers_mut(&mut self) -> &mut FxHashMap<String, i64> {
        &mut self.integers
    }

    pub(crate) fn reals(&self) -> &FxHashMap<String, f64> {
        &self.reals
    }

    pub(crate) fn reals_mut(&mut self) -> &mut FxHashMap<String, f64> {
        &mut self.reals
    }

    pub(crate) fn booleans(&self) -> &FxHashMap<String, bool> {
        &self.booleans
    }

    pub(crate) fn booleans_mut(&mut self) -> &mut FxHashMap<String, bool> {
        &mut self.booleans
    }

    pub(crate) fn enumerations(&self) -> &FxHashMap<String, String> {
        &self.enumerations
    }

    pub(crate) fn enumerations_mut(&mut self) -> &mut FxHashMap<String, String> {
        &mut self.enumerations
    }

    pub(crate) fn dimensions(&self) -> &FxHashMap<String, Vec<i64>> {
        &self.dimensions
    }

    pub(crate) fn dimensions_mut(&mut self) -> &mut FxHashMap<String, Vec<i64>> {
        &mut self.dimensions
    }

    pub(crate) fn aggregates(&self) -> &FxHashMap<String, Value> {
        &self.aggregates
    }

    pub(crate) fn aggregates_mut(&mut self) -> &mut FxHashMap<String, Value> {
        &mut self.aggregates
    }
}
