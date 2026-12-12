//! Flat-to-DAE construction for the Rumoca compiler.
//!
//! Production lowering returns only the immutable schema-v11 DAE assembled by
//! [`rumoca_ir_dae::Dae::construct`]. Unsupported semantic owners fail with a
//! typed, source-bearing error before construction; there is no mutable DAE
//! draft, validator pass, superseded representation, or fallback value.

pub mod balance;
mod construction;
mod errors;

use rumoca_core::SourceMap;
use rumoca_ir_dae as dae;
use rumoca_ir_flat as flat;

pub use balance::{BalanceBreakdown, BalanceDetail};
pub use errors::{ToDaeError, ToDaeResult};

/// A completed canonical DAE and the source analysis that issued its evidence.
///
/// Only this phase constructs the result, after every DAE construction check
/// succeeds. Consumers move its matched parts without analyzing Flat again.
pub struct DaeConstructionResult {
    dae: dae::Dae,
    balance_detail: BalanceDetail,
    structural_selections: Vec<StructuralSelection>,
    unevaluated_calls: Vec<UnevaluatedCallEquation>,
}

/// The parts of a [`DaeConstructionResult`], moved out together.
pub struct DaeConstructionParts {
    pub dae: dae::Dae,
    pub balance_detail: BalanceDetail,
    /// Owners whose folded parameter guards fix parameters at translation.
    pub structural_selections: Vec<StructuralSelection>,
    /// Function-call equations (MLS §8.3) whose function is not evaluated.
    pub unevaluated_calls: Vec<UnevaluatedCallEquation>,
}

impl DaeConstructionResult {
    pub fn into_parts(self) -> DaeConstructionParts {
        DaeConstructionParts {
            dae: self.dae,
            balance_detail: self.balance_detail,
            structural_selections: self.structural_selections,
            unevaluated_calls: self.unevaluated_calls,
        }
    }
}

/// Options of the Flat-to-DAE construction.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ToDaeOptions {
    /// Keep an equation conditional whose guard reads a tunable parameter as a
    /// run-time branch also where its arms read different unknowns by value,
    /// as long as they read the same unknowns under `der` and `pre`
    /// (SPEC_0040 DAE-C22 otherwise selects the arm at translation and fixes
    /// the parameters the guard reads). The states and the number of
    /// equations then do not depend on the arm. For a host that sets
    /// parameters at run time and evaluates the equations, such as a Base
    /// Modelica reader or an FMU in DAE mode.
    pub retain_parameter_guards: bool,
}

/// Construct the canonical DAE while transferring the source-map snapshot that
/// resolves every retained provenance range.
pub fn to_dae(flat: &flat::Model, source_map: SourceMap) -> Result<dae::Dae, ToDaeError> {
    construction::construct(flat, source_map)
}

/// Construct the canonical DAE and its evidence from one prepared Flat analysis.
pub fn to_dae_with_evidence(
    flat: &flat::Model,
    source_map: SourceMap,
) -> Result<DaeConstructionResult, ToDaeError> {
    construction::construct_with_evidence(flat, source_map, ToDaeOptions::default())
}

/// [`to_dae_with_evidence`] under the given [`ToDaeOptions`].
pub fn to_dae_with_options(
    flat: &flat::Model,
    source_map: SourceMap,
    options: ToDaeOptions,
) -> Result<DaeConstructionResult, ToDaeError> {
    construction::construct_with_evidence(flat, source_map, options)
}

pub use construction::{StructuralSelection, UnevaluatedCallEquation};
pub mod function_normalization;

/// The balance evidence together with every owner whose folded parameter
/// guard fixes parameters at translation (SPEC_0040 DAE-C22), from one
/// analysis of the Flat model.
pub fn construction_evidence(
    flat: &flat::Model,
) -> Result<(BalanceDetail, Vec<StructuralSelection>), ToDaeError> {
    construction::construction_evidence(flat)
}
