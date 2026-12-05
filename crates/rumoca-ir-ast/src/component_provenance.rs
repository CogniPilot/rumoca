//! Class provenance of component instances: which class each class-typed
//! component of an instantiated model is an instance of, and how its
//! declaration changed that class. Plain data, produced on request by
//! `rumoca_phase_instantiate::component_provenance`; no phase reads it.

use serde::Serialize;

/// Class provenance of one class-typed component instance (model, block,
/// connector or record).
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ComponentProvenance {
    /// Instance path, e.g. `plant.sub` or `d[2]` (display only).
    pub path: String,
    /// Qualified name of the class instantiated, after redeclarations.
    pub class_name: Option<String>,
    /// Qualified name of the class the declaration names.
    pub declared_class: Option<String>,
    /// Source file of the instantiated class.
    pub class_file: Option<String>,
    /// Qualified names of the classes the instantiated class extends,
    /// transitively, in declaration order.
    pub extends: Vec<String>,
    /// The instantiated class differs from the declared class.
    pub redeclared: bool,
    /// A modifier of the declaration is a `redeclare`.
    pub redeclare_modifiers: bool,
    /// Replaceable classes inside the instance are selected differently from
    /// their declarations.
    pub class_overrides: bool,
    /// The modifiers written on the declaration, in source order.
    pub modifiers: Vec<ModifierProvenance>,
    /// The parameters and constants that are direct members of the instance.
    pub parameters: Vec<ParameterProvenance>,
}

/// One modifier of a component declaration, e.g. `bound = 0.03`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ModifierProvenance {
    /// The modified element as written (`bound`, `x.start`); empty when the
    /// modifier names none.
    pub name: String,
    pub each: bool,
    pub is_final: bool,
    pub redeclare: bool,
}

/// One parameter or constant member of an instance.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ParameterProvenance {
    /// Member name (`bound`).
    pub name: String,
    /// Instance path of the member, e.g. `d[2].bound` (display only).
    pub path: String,
}
