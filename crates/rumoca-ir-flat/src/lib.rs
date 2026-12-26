//! Flat Model IR for the Rumoca compiler.
//!
//! This crate defines the Flat Model (MLS §5.6), which represents
//! the flat equation system with globally unique variable names.
//!
//! The Flat Model is produced by the flatten phase from the Instance Tree.

mod assertion_levels;
mod canonical;
pub mod clocks;
pub mod connections;
mod model_rewrite;
pub mod name_utils;
pub mod source_view;
pub mod visitor;
mod when_equations;

use std::collections::HashMap;

#[cfg(test)]
mod tests;

use indexmap::{IndexMap, IndexSet};
#[cfg(test)]
use rumoca_core::Literal;
use rumoca_core::{
    BuiltinFunction, Causality, ClassType, ComponentReference, ComprehensionTemplate, DefId,
    EffectiveType, Expression, ForIndex, Function, FunctionInstanceId, FunctionShapeContractError,
    InstanceId, Reference, RegularForFamily, Span, StateSelect, Statement, StatementBlock,
    StructuredIndexDomain, Subscript, TypeId, VarName, Variability,
};
use serde::{Deserialize, Serialize};

pub type VarNameIndexMap<V> = IndexMap<VarName, V, rustc_hash::FxBuildHasher>;
pub type InstanceRelationMap = IndexMap<InstanceId, InstanceRelation, rustc_hash::FxBuildHasher>;
pub type TypeIdentityMap = IndexMap<DefId, TypeId, rustc_hash::FxBuildHasher>;

/// Exact canonical identities of the predefined scalar types.
///
/// These IDs are copied from the resolved `TypeTable` once. Downstream
/// semantics compare identities; rendered type names remain presentation data.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct PredefinedTypeIds {
    pub real: TypeId,
    pub integer: TypeId,
    pub boolean: TypeId,
    pub string: TypeId,
    pub clock: TypeId,
}

impl PredefinedTypeIds {
    pub fn is_complete(self) -> bool {
        let identities = [
            self.real,
            self.integer,
            self.boolean,
            self.string,
            self.clock,
        ];
        identities.iter().all(|identity| !identity.is_unknown())
            && identities
                .iter()
                .enumerate()
                .all(|(index, identity)| !identities[..index].contains(identity))
    }
}

// Re-export connection types
pub use connections::{
    ConnectedVariable, ConnectionGraph, ConnectionSet, ConnectionSets, EqualityConstraint,
    GraphEdge, GraphNode, RootStatus, SpanningTree, SpanningTreeEdge,
};

// Re-export clock types
pub use clocks::{
    BaseClock, BaseClockPartition, ClockAssociation, ClockKind, ClockPartitionError,
    ClockPartitions, SubClock, SubClockPartition,
};
pub use name_utils::component_base_name;

// Re-export visitor types
pub use visitor::{
    AlgorithmOutputCollector, ContainsDerChecker, FallibleStatementVisitor, FunctionCallCollector,
    StateVariableCollector, StatementScope, StatementVisitor, VarRefCollector,
};

pub use assertion_levels::{AssertionLevel, AssertionLevelLiterals};
pub use model_rewrite::{inline_call_results, rewrite_model_expressions};
pub use when_equations::{WhenBranch, WhenChain, WhenEquation};

/// One record-returning call that several field bindings read (MLS §7.2.3).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct CallResult {
    /// The call, qualified and lowered once.
    pub call: Expression,
    /// The record component whose binding is the call. Its fields' bindings
    /// were written in its scope, so names in the call resolve there.
    pub record: rumoca_core::VarName,
    /// Source span of the record binding the call came from.
    pub span: Span,
}

/// The model's shared calls, indexed by [`rumoca_core::CallResultId`].
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
#[serde(transparent)]
pub struct CallResults(Vec<CallResult>);

impl CallResults {
    /// Store `entry` and return the id its readers use.
    pub fn push(&mut self, entry: CallResult) -> rumoca_core::CallResultId {
        let id = rumoca_core::CallResultId(
            u32::try_from(self.0.len()).expect("fewer than 2^32 shared calls"),
        );
        self.0.push(entry);
        id
    }

    pub fn get(&self, id: rumoca_core::CallResultId) -> Option<&CallResult> {
        self.0.get(id.index())
    }

    pub fn get_mut(&mut self, id: rumoca_core::CallResultId) -> Option<&mut CallResult> {
        self.0.get_mut(id.index())
    }

    pub fn iter(&self) -> impl Iterator<Item = (rumoca_core::CallResultId, &CallResult)> {
        self.0
            .iter()
            .enumerate()
            .map(|(index, entry)| (rumoca_core::CallResultId(index as u32), entry))
    }

    pub fn iter_mut(&mut self) -> impl Iterator<Item = &mut CallResult> {
        self.0.iter_mut()
    }

    pub fn len(&self) -> usize {
        self.0.len()
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }
}

impl rumoca_core::CallResultTable for CallResults {
    fn call_result(&self, id: rumoca_core::CallResultId) -> Option<&Expression> {
        self.get(id).map(|entry| &entry.call)
    }
}

impl rumoca_core::CallResultTable for Model {
    fn call_result(&self, id: rumoca_core::CallResultId) -> Option<&Expression> {
        self.call_results.call_result(id)
    }
}

/// MLS §5.6: "flat equation system with globally unique variable names"
///
/// The Flat Model is the result of flattening, containing all variables
/// with globally unique names and all equations ready for analysis.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Model {
    /// Exact Resolve identity of the predefined `String` declaration.
    ///
    /// Production flattening always supplies this from `ScopeTree`; downstream
    /// phases use it to distinguish the predefined conversion operator from a
    /// shadowing user declaration without rendered-name lookup.
    pub predefined_string_declaration: Option<DefId>,
    /// Exact canonical identities for predefined scalar types.
    pub predefined_types: PredefinedTypeIds,
    /// Resolved effective type descriptors keyed by the exact `TypeId` stored
    /// on each concrete variable or aggregate instance.
    pub effective_types: IndexMap<TypeId, EffectiveType, rustc_hash::FxBuildHasher>,
    /// Effective type identities whose exact canonical root is an enumeration.
    pub enumeration_types: IndexSet<TypeId>,
    /// Exact nominal type identity keyed by resolved declaration provenance.
    pub type_ids_by_def_id: TypeIdentityMap,
    /// Canonical type identities proven to denote enumerations.
    pub enumeration_type_roots: IndexSet<TypeId>,
    /// All variables with globally unique names.
    pub variables: VarNameIndexMap<Variable>,
    /// Resolved record containers retained for record-equation lowering.
    ///
    /// Record fields remain the authoritative Flat variables. This table only
    /// preserves the compact type identity discarded when containers expand.
    #[serde(default)]
    pub record_instances: VarNameIndexMap<RecordInstance>,
    /// Record-returning calls shared by field bindings, indexed by
    /// [`rumoca_core::CallResultId`]. MLS §7.2.3: `p = f(a)` is one evaluation
    /// of `f`; each field binding of `p` reads its field of this one entry
    /// through [`Expression::CallResult`] instead of holding a copy of the call.
    #[serde(default, skip_serializing_if = "CallResults::is_empty")]
    pub call_results: CallResults,
    /// Public Simulation component connectors, identified before class
    /// containers are erased and retained for FMI export.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub terminal_declarations: Vec<rumoca_core::simulation_terminal::TerminalDeclaration>,
    /// Resolved field layout for each record declaration used by an instance.
    ///
    /// This is type metadata, not callable-function reachability. Record
    /// equations use it to preserve one tensor equation per declared field.
    pub record_types: IndexMap<DefId, RecordType, rustc_hash::FxBuildHasher>,
    /// Declared flat-output type name for each variable (e.g., Boolean, Integer, MyEnum).
    ///
    /// Keys match `variables` and values preserve resolved type identity for rendering.
    #[serde(default)]
    pub variable_type_names: VarNameIndexMap<String>,
    /// The class each variable was declared with, before resolving short-class
    /// aliases (e.g. `Modelica.Units.SI.Force` where `variable_type_names`
    /// holds `Real`); absent for a built-in type. Descriptive metadata.
    #[serde(default)]
    pub variable_declared_type_names: VarNameIndexMap<String>,
    /// Flat-output `final` qualifier flags keyed by variable name (MLS §7.2.6).
    ///
    /// When present and true, codegen should emit `final` before the declaration prefix.
    #[serde(default)]
    pub variable_final_flags: VarNameIndexMap<bool>,
    /// Regular equations (0 = residual form).
    pub equations: Vec<Equation>,
    /// Structured source equation families for regular equations.
    #[serde(default)]
    pub structured_equations: Vec<StructuredEquationFamily>,
    /// Runtime assertion equations from regular equation sections (MLS §8.3.7).
    ///
    /// Assertions are preserved for flat output but do not contribute to DAE
    /// equation balance/unknown counts.
    #[serde(default)]
    pub assert_equations: Vec<AssertEquation>,
    /// Initial equations (0 = residual form).
    pub initial_equations: Vec<Equation>,
    /// Structured source equation families for initial equations.
    #[serde(default)]
    pub initial_structured_equations: Vec<StructuredEquationFamily>,
    /// Runtime assertion equations from initial equation sections (MLS §8.6, §8.3.7).
    #[serde(default)]
    pub initial_assert_equations: Vec<AssertEquation>,
    /// Algorithm sections.
    pub algorithms: Vec<Algorithm>,
    /// Initial algorithm sections.
    pub initial_algorithms: Vec<Algorithm>,
    /// Complete source `when`/`elsewhen` equation owners.
    pub when_chains: Vec<WhenChain>,
    /// User-defined functions used by this model (MLS §12).
    pub functions: VarNameIndexMap<Function>,
    /// True if the model is declared with the `partial` keyword.
    /// MLS §4.7: Partial models are incomplete and shouldn't be balance-checked.
    pub is_partial: bool,
    /// Where the root class is declared (its name token), when the source has
    /// one: the span a refusal of the root class points at.
    #[serde(default)]
    pub root_class_span: Option<Span>,
    /// The class type of the root model (model, connector, record, etc.)
    #[serde(default)]
    pub class_type: ClassType,
    /// Optional description string from the root class declaration.
    pub model_description: Option<String>,
    /// Connectors with Connections.root() declarations (MLS §9.4.1).
    /// These are definite roots for overconstrained connectors, providing
    /// implicit equations that don't need to come from external connections.
    /// Stores the full path to the overconstrained record (e.g., "pin_p.reference").
    #[serde(default)]
    pub definite_roots: IndexSet<String>,
    /// Branches from Connections.branch(a, b) calls (MLS §9.4).
    /// Required edges in the virtual connection graph.
    #[serde(default)]
    pub branches: Vec<(String, String)>,
    /// Optional edges derived from connect() statements for overconstrained nodes (MLS §9.4).
    /// These are used together with `branches` when building the virtual connection graph.
    #[serde(default)]
    pub optional_edges: Vec<(String, String)>,
    /// Potential roots from Connections.potentialRoot(a, priority) calls (MLS §9.4).
    #[serde(default)]
    pub potential_roots: Vec<(String, i64)>,
    /// Branch selections flatten made by evaluating a parameter guard at
    /// translation (SPEC_0040 DAE-C22): an if-equation whose branches differ
    /// in equation count or in the variables they differentiate.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parameter_branch_selections: Vec<ParameterBranchSelection>,
    /// Names of public top-level components whose class type is `connector` (MLS §4.7).
    /// Per MLS §4.7, only flow variables in top-level public connector components
    /// count toward the local equation size for balance checking. Components of
    /// type `model` or `block` (like Delta in transformers) are NOT interface
    /// connectors even if they contain connectors internally.
    #[serde(default)]
    pub top_level_connectors: IndexSet<String>,
    /// Names of public top-level components declared with `input` causality.
    /// Fields of these components (e.g., `state.phase` from `input Record state`)
    /// are external inputs and should NOT be promoted to algebraic unknowns,
    /// unlike sub-component inputs from type interfaces (MLS §4.4.2.2).
    #[serde(default)]
    pub top_level_input_components: IndexSet<String>,
    /// Public top-level components declared with `output` causality.
    /// Their record fields inherit the public interface prefix under
    /// MLS §4.4.2.2, independently of their runtime role (SPEC_0040 DAE-C24).
    #[serde(default)]
    pub top_level_output_components: IndexSet<String>,
    /// Conservative scalar budget for VCG break-edge equations (MLS §9.4).
    /// Break edges are lowered to their declared `equalityConstraint` equations
    /// during connection generation. Balance accounting retains this metadata
    /// to validate the resulting equation inventory.
    #[serde(default)]
    pub oc_break_edge_scalar_count: usize,
    /// Enumeration literal ordinal map (MLS §4.9.5, 1-based ordinals).
    ///
    /// Keys are canonical literal paths (e.g.
    /// `Modelica.Electrical.Digital.Interfaces.Logic.'1'`), values are
    /// integer ordinals used by runtime numeric evaluation.
    #[serde(default)]
    pub enum_literal_ordinals: IndexMap<String, i64>,
    /// Declaration of each enumeration type, keyed by the exact canonical type
    /// identity of `enumeration_type_roots` (MLS §4.9.5).
    #[serde(default)]
    pub enumeration_declarations: IndexMap<TypeId, rumoca_core::EnumerationDeclaration>,
    /// Exact occurrence graph transferred from the instantiated tree.
    ///
    /// Source `DefId`s remain declaration provenance. Concrete containment and
    /// aggregate-to-materialization proofs use `InstanceId` exclusively.
    pub instance_relations: InstanceRelationMap,
    /// Package constants read by declaration identity alone while two or more
    /// packages expose them with different values (MLS 3.7 section 7.3): the
    /// value used is the last exposure recorded, which may not be the package
    /// the read meant. Reported as a warning, never used for semantics.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub package_constant_ambiguities: Vec<PackageConstantAmbiguity>,
    /// Standalone calls whose effects could not be represented as flat equations.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub ignored_call_equations: Vec<IgnoredCallEquation>,
}

/// One package constant whose value depended on which exposing package was
/// recorded last (see `Model::package_constant_ambiguities`).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PackageConstantAmbiguity {
    /// The constant as declared, e.g. `Modelica.Media.Interfaces.PartialMedium.nS`.
    pub constant: String,
    /// The packages that expose it with differing values, sorted.
    pub packages: Vec<String>,
    /// The package whose value was used.
    pub used: String,
    /// Where the constant was read, when the read carries a source location.
    pub span: Option<rumoca_core::Span>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum InstanceKind {
    Class,
    Aggregate,
    Materialized,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct InstanceRelation {
    pub owner: Option<InstanceId>,
    pub declaration: Option<DefId>,
    pub indices: Box<[i64]>,
    pub kind: InstanceKind,
}

/// Source provenance for a standalone function-call equation that was omitted.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct IgnoredCallEquation {
    pub function: String,
    pub span: Span,
}

/// Compact resolved identity for a record container expanded into Flat fields.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct RecordInstance {
    pub instance_id: InstanceId,
    pub component_ref: ComponentReference,
    pub source_span: Span,
    pub effective_type_id: TypeId,
    pub type_name: String,
    pub type_def_id: DefId,
    pub dims: Vec<i64>,
}

/// Resolved field layout of one record declaration.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct RecordType {
    pub name: String,
    pub fields: Vec<RecordField>,
}

/// One declared record field retained for exact Flat-to-DAE expansion.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct RecordField {
    pub name: String,
    pub def_id: DefId,
    pub dims: Vec<i64>,
}

impl Model {
    /// Create a new empty flat model.
    pub fn new() -> Self {
        Self::default()
    }

    /// Add a variable to the model.
    pub fn add_variable(&mut self, name: VarName, var: Variable) {
        self.variables.insert(name, var);
    }

    /// Add an equation to the model.
    pub fn add_equation(&mut self, eq: Equation) {
        self.equations.push(eq);
    }

    /// Add a structured source equation family for regular equations.
    pub fn add_structured_equation(&mut self, family: StructuredEquationFamily) {
        self.structured_equations.push(family);
    }

    /// Add an initial equation to the model.
    pub fn add_initial_equation(&mut self, eq: Equation) {
        self.initial_equations.push(eq);
    }

    /// Add a structured source equation family for initial equations.
    pub fn add_initial_structured_equation(&mut self, family: StructuredEquationFamily) {
        self.initial_structured_equations.push(family);
    }

    /// Add a function definition to the model.
    pub fn add_function(&mut self, mut func: Function) {
        let instance_id = self
            .functions
            .get(&func.name)
            .and_then(|existing| existing.instance_id)
            .unwrap_or_else(|| next_function_instance_id(&self.functions));
        func.instance_id = Some(instance_id);
        self.functions.insert(func.name.clone(), func);
    }

    /// Get a function definition by name.
    pub fn get_function(&self, name: &VarName) -> Option<&Function> {
        self.functions.get(name)
    }

    /// Get a function by its exact collected instance identity.
    pub fn get_function_instance(&self, instance_id: FunctionInstanceId) -> Option<&Function> {
        self.functions
            .values()
            .find(|function| function.instance_id == Some(instance_id))
    }

    /// Register one occurrence that flattening materializes itself and return
    /// its exact identity.
    ///
    /// Instantiation elides occurrences whose component contributes no
    /// materialized member, such as a zero-sized array that expressions still
    /// reference (MLS §10.3.4). The resulting Flat variable is still a distinct
    /// occurrence, so the aggregate allocates an identity beyond every
    /// transferred one instead of leaving the field unset.
    pub fn materialize_instance(&mut self, relation: InstanceRelation) -> InstanceId {
        let instance_id = next_instance_id(&self.instance_relations);
        self.instance_relations.insert(instance_id, relation);
        instance_id
    }

    /// Get the number of equations.
    pub fn num_equations(&self) -> usize {
        self.equations.len()
    }

    /// Return parameter names that are fixed at initialization but have no binding equation.
    ///
    /// Per MLS §8.6, parameters default to `fixed=true`. For standalone simulation,
    /// fixed parameters should have explicit bindings.
    pub fn unbound_fixed_parameters(&self) -> Vec<VarName> {
        self.variables
            .iter()
            .filter_map(|(name, var)| {
                // A parameter's `fixed` is uniform (flatten refuses non-uniform
                // parameter arrays, EF033), so the whole-declaration reduction
                // is exact and the default is `fixed = true` when absent.
                if matches!(var.variability, Variability::Parameter(_))
                    && var.fixed_uniform().unwrap_or(true)
                    && var.binding.is_none()
                    && !matches!(var.shape_size(), Ok(0))
                {
                    Some(name.clone())
                } else {
                    None
                }
            })
            .collect()
    }

    /// True if any fixed parameter has no binding equation.
    pub fn has_unbound_fixed_parameters(&self) -> bool {
        self.variables.values().any(|var| {
            // Parameter `fixed` is uniform (non-uniform parameter arrays are
            // refused in flatten, EF033), so this whole-declaration reduction
            // is exact.
            matches!(var.variability, Variability::Parameter(_))
                && var.fixed_uniform().unwrap_or(true)
                && var.binding.is_none()
                && !matches!(var.shape_size(), Ok(0))
        })
    }

    pub fn validate_shape_contract(&self) -> Result<(), ModelShapeContractError> {
        let mut variable_instances = IndexMap::new();
        for (key, variable) in &self.variables {
            if key != &variable.name {
                return Err(ModelShapeContractError::VariableKeyNameMismatch {
                    key: key.clone(),
                    name: variable.name.clone(),
                    span: variable.source_span,
                });
            }
            variable
                .validate_shape_contract()
                .map_err(ModelShapeContractError::Variable)?;
            if variable.instance_id.is_unset() {
                return Err(ModelShapeContractError::MissingVariableInstanceId {
                    variable: variable.name.clone(),
                    span: variable.source_span,
                });
            }
            if let Some(first) =
                variable_instances.insert(variable.instance_id, variable.name.clone())
            {
                return Err(ModelShapeContractError::DuplicateVariableInstanceId {
                    instance_id: variable.instance_id,
                    first,
                    second: variable.name.clone(),
                    span: variable.source_span,
                });
            }
        }
        let mut record_instances = IndexMap::new();
        for (key, record) in &self.record_instances {
            if record.instance_id.is_unset() {
                return Err(ModelShapeContractError::MissingRecordInstanceId {
                    record: key.clone(),
                    span: record.source_span,
                });
            }
            if let Some(first) = record_instances.insert(record.instance_id, key.clone()) {
                return Err(ModelShapeContractError::DuplicateRecordInstanceId {
                    instance_id: record.instance_id,
                    first,
                    second: key.clone(),
                    span: record.source_span,
                });
            }
        }
        let mut function_instances = IndexMap::new();
        for (key, function) in &self.functions {
            if key != &function.name {
                return Err(ModelShapeContractError::FunctionKeyNameMismatch {
                    key: key.clone(),
                    name: function.name.clone(),
                    span: function.span,
                });
            }
            function
                .validate_shape_contract()
                .map_err(ModelShapeContractError::Function)?;
            let instance_id = function.instance_id.ok_or_else(|| {
                ModelShapeContractError::MissingFunctionInstanceId {
                    function: function.name.clone(),
                    span: function.span,
                }
            })?;
            if let Some(first) = function_instances.insert(instance_id, function.name.clone()) {
                return Err(ModelShapeContractError::DuplicateFunctionInstanceId {
                    instance_id,
                    first,
                    second: function.name.clone(),
                    span: function.span,
                });
            }
        }
        Ok(())
    }

    /// Issue exact effective identities after every Flat shape producer has run.
    ///
    /// Typecheck supplies nominal/canonical identity. Flattening can settle a
    /// component dimension later from a binding or an enclosing structured
    /// array domain, so the finalized Flat constructor interns that complete
    /// occurrence shape before exposing the model downstream.
    pub fn finalize_effective_type_shapes(&mut self) -> Result<(), ModelShapeContractError> {
        let mut identities = self
            .effective_types
            .iter()
            .map(|(&id, effective)| (effective.clone(), id))
            .collect::<HashMap<_, _>>();
        let mut next_id = self
            .effective_types
            .keys()
            .map(TypeId::index)
            .max()
            .and_then(|index| index.checked_add(1));
        let mut interner = EffectiveShapeInterner {
            catalog: &mut self.effective_types,
            enumeration_types: &mut self.enumeration_types,
            identities: &mut identities,
            next_id: &mut next_id,
        };

        for (name, variable) in &mut self.variables {
            variable
                .validate_shape_contract()
                .map_err(ModelShapeContractError::Variable)?;
            variable.type_id =
                interner.intern(variable.type_id, &variable.dims, name, variable.source_span)?;
        }
        for (name, record) in &mut self.record_instances {
            record.effective_type_id = interner.intern(
                record.effective_type_id,
                &record.dims,
                name,
                record.source_span,
            )?;
        }
        Ok(())
    }

    fn validate_effective_type_shape(
        &self,
        owner: &VarName,
        type_id: TypeId,
        dimensions: &[i64],
        span: Span,
    ) -> Result<(), ModelShapeContractError> {
        let Some(effective) = self.effective_types.get(&type_id) else {
            return Err(ModelShapeContractError::MissingEffectiveType {
                owner: owner.clone(),
                type_id,
                span,
            });
        };
        if effective.dimensions() != dimensions {
            return Err(ModelShapeContractError::EffectiveTypeShapeMismatch {
                owner: owner.clone(),
                type_id,
                effective_dimensions: effective.dimensions().to_vec(),
                occurrence_dimensions: dimensions.to_vec(),
                span,
            });
        }
        Ok(())
    }

    /// Validate the complete finalized Flat-IR stage contract.
    pub fn validate(&self) -> Result<(), ModelShapeContractError> {
        self.validate_shape_contract()?;
        for (name, variable) in &self.variables {
            self.validate_effective_type_shape(
                name,
                variable.type_id,
                &variable.dims,
                variable.source_span,
            )?;
        }
        for (name, record) in &self.record_instances {
            self.validate_effective_type_shape(
                name,
                record.effective_type_id,
                &record.dims,
                record.source_span,
            )?;
        }
        Ok(())
    }
}

struct EffectiveShapeInterner<'a> {
    catalog: &'a mut IndexMap<TypeId, EffectiveType, rustc_hash::FxBuildHasher>,
    enumeration_types: &'a mut IndexSet<TypeId>,
    identities: &'a mut HashMap<EffectiveType, TypeId>,
    next_id: &'a mut Option<u32>,
}

impl EffectiveShapeInterner<'_> {
    fn intern(
        &mut self,
        established_id: TypeId,
        dimensions: &[i64],
        owner: &VarName,
        span: Span,
    ) -> Result<TypeId, ModelShapeContractError> {
        let Some(established) = self.catalog.get(&established_id) else {
            return Err(ModelShapeContractError::MissingEffectiveType {
                owner: owner.clone(),
                type_id: established_id,
                span,
            });
        };
        if established.dimensions() == dimensions {
            return Ok(established_id);
        }
        let desired = EffectiveType::new(
            established.nominal_type(),
            established.canonical_type(),
            dimensions.to_vec(),
        )
        .map_err(|_| ModelShapeContractError::InvalidEffectiveTypeShape {
            owner: owner.clone(),
            dimensions: dimensions.to_vec(),
            span,
        })?;
        if let Some(&identity) = self.identities.get(&desired) {
            return Ok(identity);
        }

        let Some(index) = self
            .next_id
            .take()
            .filter(|index| *index != TypeId::UNKNOWN.index())
        else {
            return Err(ModelShapeContractError::EffectiveTypeIdentityExhausted {
                owner: owner.clone(),
                span,
            });
        };
        *self.next_id = index.checked_add(1);
        let identity = TypeId::new(index);
        if self.enumeration_types.contains(&established_id) {
            self.enumeration_types.insert(identity);
        }
        self.identities.insert(desired.clone(), identity);
        self.catalog.insert(identity, desired);
        Ok(identity)
    }
}

/// First occurrence identity above every identity in the occurrence graph.
///
/// Occurrence identities are one-based, so an empty graph yields the first
/// allocatable identity rather than the reserved unset value.
fn next_instance_id(relations: &InstanceRelationMap) -> InstanceId {
    let highest = relations
        .keys()
        .map(|instance_id| instance_id.index())
        .max()
        .unwrap_or(InstanceId::UNSET.index());
    InstanceId::new(
        highest
            .checked_add(1)
            .expect("Flat occurrence identity space exhausted"),
    )
}

fn next_function_instance_id(functions: &VarNameIndexMap<Function>) -> FunctionInstanceId {
    let Some(last) = functions
        .values()
        .filter_map(|function| function.instance_id)
        .map(FunctionInstanceId::index)
        .max()
    else {
        return FunctionInstanceId::new(0);
    };
    FunctionInstanceId::new(
        last.checked_add(1)
            .expect("Flat function instance identity space exhausted"),
    )
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ModelShapeContractError {
    Variable(VariableShapeContractError),
    Function(FunctionShapeContractError),
    VariableKeyNameMismatch {
        key: VarName,
        name: VarName,
        span: Span,
    },
    FunctionKeyNameMismatch {
        key: VarName,
        name: VarName,
        span: Span,
    },
    MissingFunctionInstanceId {
        function: VarName,
        span: Span,
    },
    DuplicateFunctionInstanceId {
        instance_id: FunctionInstanceId,
        first: VarName,
        second: VarName,
        span: Span,
    },
    MissingVariableInstanceId {
        variable: VarName,
        span: Span,
    },
    DuplicateVariableInstanceId {
        instance_id: InstanceId,
        first: VarName,
        second: VarName,
        span: Span,
    },
    MissingRecordInstanceId {
        record: VarName,
        span: Span,
    },
    DuplicateRecordInstanceId {
        instance_id: InstanceId,
        first: VarName,
        second: VarName,
        span: Span,
    },
    MissingEffectiveType {
        owner: VarName,
        type_id: TypeId,
        span: Span,
    },
    EffectiveTypeShapeMismatch {
        owner: VarName,
        type_id: TypeId,
        effective_dimensions: Vec<i64>,
        occurrence_dimensions: Vec<i64>,
        span: Span,
    },
    InvalidEffectiveTypeShape {
        owner: VarName,
        dimensions: Vec<i64>,
        span: Span,
    },
    EffectiveTypeIdentityExhausted {
        owner: VarName,
        span: Span,
    },
}

impl ModelShapeContractError {
    pub fn span(&self) -> Span {
        match self {
            Self::Variable(error) => error.span(),
            Self::Function(error) => error.span(),
            Self::VariableKeyNameMismatch { span, .. }
            | Self::FunctionKeyNameMismatch { span, .. }
            | Self::MissingFunctionInstanceId { span, .. }
            | Self::DuplicateFunctionInstanceId { span, .. }
            | Self::MissingVariableInstanceId { span, .. }
            | Self::DuplicateVariableInstanceId { span, .. }
            | Self::MissingRecordInstanceId { span, .. }
            | Self::DuplicateRecordInstanceId { span, .. }
            | Self::MissingEffectiveType { span, .. }
            | Self::EffectiveTypeShapeMismatch { span, .. }
            | Self::InvalidEffectiveTypeShape { span, .. }
            | Self::EffectiveTypeIdentityExhausted { span, .. } => *span,
        }
    }
}

/// Flat variable with globally unique name.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Variable {
    /// Exact runtime occurrence identity allocated by instantiation.
    pub instance_id: InstanceId,
    /// Globally unique flat name.
    pub name: VarName,
    /// Structured component reference that produced this flattened variable.
    ///
    /// The rendered flat name is display/protocol data. Compiler logic that
    /// needs path structure or resolved identity should use this reference
    /// instead of reparsing `name`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub component_ref: Option<ComponentReference>,
    /// Source span for the component declaration that produced this flat variable.
    pub source_span: Span,
    /// Reference to the type in the TypeTable.
    pub type_id: TypeId,
    /// Variability (constant, parameter, discrete, continuous).
    pub variability: Variability,
    /// Causality (input, output, or empty).
    pub causality: Causality,
    /// Flow prefix.
    pub flow: bool,
    /// Stream prefix.
    pub stream: bool,
    /// Resolved array dimensions (preserved per SPEC_0007 and SPEC_0032).
    pub dims: Vec<i64>,
    /// True if this variable is used in connection equations.
    pub connected: bool,

    // Resolved attributes
    /// Start value attribute.
    pub start: Option<Expression>,
    /// Where the start was written (MLS §8.6.2); `None` when the declaration
    /// writes no start and `start` holds only a default.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub start_origin: Option<rumoca_core::StartOrigin>,
    /// Fixed attribute, scalarized per array element (MLS §4.8, §4.8.6). A
    /// single value broadcasts over every element; an array carries one value
    /// per element.
    pub fixed: Option<Vec<bool>>,
    /// Minimum value attribute.
    pub min: Option<Expression>,
    /// Maximum value attribute.
    pub max: Option<Expression>,
    /// Nominal value attribute.
    pub nominal: Option<Expression>,
    /// Quantity string attribute.
    pub quantity: Option<String>,
    /// Unit string attribute.
    pub unit: Option<String>,
    /// Display-unit string attribute.
    pub display_unit: Option<String>,
    /// Optional declaration description string (`"..."` after declaration).
    pub description: Option<String>,
    /// State selection hint.
    pub state_select: StateSelect,

    /// Binding equation value.
    pub binding: Option<Expression>,
    /// The model component hierarchy level the binding was set on (MLS §8.6.2).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub binding_level: Option<u32>,
    /// True if binding came from a modification rather than declaration.
    pub binding_from_modification: bool,
    /// True if this parameter has annotation(Evaluate=true) or is declared final.
    /// Structural parameters can be evaluated at compile time for if-equation
    /// branch selection (MLS §18.3).
    pub evaluate: bool,
    /// True if the declaration writes `annotation(Evaluate = false)`, which
    /// makes the parameter non-evaluable (MLS §4.5, §18.6).
    #[serde(default)]
    pub evaluate_refused: bool,

    /// True if this variable's base type is Integer or Boolean (MLS §4.5).
    /// Such variables are discrete by default even without explicit `discrete` prefix.
    /// This is used during variable classification to correctly identify discrete
    /// variables for the DAE balance calculation.
    #[serde(default)]
    pub is_discrete_type: bool,
    /// True if this variable is a primitive type (Real, Integer, Boolean, String).
    /// Record-typed variables (like Complex with .re and .im fields) are not primitive.
    /// Non-primitive variables should not be counted as unknowns since their fields
    /// are counted separately. MLS §4.8: Balance checking uses expanded scalar counts.
    #[serde(default)]
    pub is_primitive: bool,

    /// True if this variable comes from an expandable connector (MLS §9.1.3).
    /// Unconnected expandable connector members without bindings are unused and
    /// shouldn't count as unknowns in the DAE balance calculation.
    #[serde(default)]
    pub from_expandable_connector: bool,

    /// True if this variable belongs to an overconstrained connector (MLS §9.4).
    /// A connector is overconstrained if its type defines an `equalityConstraint` function.
    #[serde(default)]
    pub is_overconstrained: bool,

    /// True if this component is declared in a protected section (MLS §4.7).
    /// Protected components are not part of the public interface and their flow
    /// variables should not count as interface flows for balance checking.
    #[serde(default)]
    pub is_protected: bool,

    /// The path of the enclosing overconstrained record (MLS §9.4).
    /// E.g., "frame_a.R" for variables frame_a.R.T and frame_a.R.w.
    /// Used to group OC variables into VCG nodes for balance correction.
    #[serde(default)]
    pub oc_record_path: Option<String>,

    /// The output size of the enclosing record's equalityConstraint function.
    /// E.g., 3 for Orientation (returns `Real[3]`).
    #[serde(default)]
    pub oc_eq_constraint_size: Option<usize>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum VariableShapeContractError {
    NegativeDimension {
        variable: VarName,
        dimension: i64,
        span: Span,
    },
}

impl VariableShapeContractError {
    pub fn span(&self) -> Span {
        match self {
            Self::NegativeDimension { span, .. } => *span,
        }
    }
}

impl Variable {
    pub fn shape_size(&self) -> Result<usize, VariableShapeContractError> {
        shape_size(&self.name, self.source_span, &self.dims)
    }

    pub fn validate_shape_contract(&self) -> Result<(), VariableShapeContractError> {
        self.shape_size().map(|_| ())
    }

    /// The `fixed` attribute reduced to a single Boolean when every element
    /// agrees (MLS §4.8): `None` when the attribute is absent or the element
    /// values differ, which a whole-declaration decision cannot represent.
    pub fn fixed_uniform(&self) -> Option<bool> {
        uniform_bool(self.fixed.as_deref())
    }

    /// The `fixed` value that governs one scalar element (MLS §4.8, §4.8.6). A
    /// single stored value broadcasts over every element; an array indexes by
    /// element position.
    pub fn fixed_scalar(&self, scalar: usize) -> Option<bool> {
        scalar_bool(self.fixed.as_deref(), scalar)
    }
}

/// Reduce a scalarized Boolean attribute to a single value when every element
/// agrees. Absent attributes and differing elements both yield `None`.
pub fn uniform_bool(values: Option<&[bool]>) -> Option<bool> {
    let values = values?;
    let first = *values.first()?;
    values.iter().all(|&value| value == first).then_some(first)
}

/// Select the scalarized Boolean value for one element, broadcasting a single
/// stored value over every element (MLS §4.8.6).
pub fn scalar_bool(values: Option<&[bool]>, scalar: usize) -> Option<bool> {
    let values = values?;
    if values.len() == 1 {
        values.first().copied()
    } else {
        values.get(scalar).copied()
    }
}

fn shape_size(
    name: &VarName,
    span: Span,
    dims: &[i64],
) -> Result<usize, VariableShapeContractError> {
    if dims.is_empty() {
        return Ok(1);
    }
    let mut size = 1usize;
    for &dimension in dims {
        let dim = usize::try_from(dimension).map_err(|_| {
            VariableShapeContractError::NegativeDimension {
                variable: name.clone(),
                dimension,
                span,
            }
        })?;
        size = size.saturating_mul(dim);
    }
    Ok(size)
}

impl Variable {
    /// Base value for struct-update construction.
    ///
    /// The occurrence identity starts unset, so every producer must supply the
    /// allocated `InstanceId` of the instance it materializes.
    pub fn empty_with_span(source_span: Span) -> Self {
        Self {
            instance_id: InstanceId::UNSET,
            name: VarName::default(),
            component_ref: None,
            source_span,
            type_id: TypeId::default(),
            variability: Variability::Empty,
            causality: Causality::Empty,
            flow: false,
            stream: false,
            dims: Vec::new(),
            connected: false,
            start: None,
            start_origin: None,
            fixed: None,
            min: None,
            max: None,
            nominal: None,
            quantity: None,
            unit: None,
            display_unit: None,
            description: None,
            state_select: StateSelect::default(),
            binding: None,
            binding_level: None,
            binding_from_modification: false,
            evaluate: false,
            evaluate_refused: false,
            is_discrete_type: false,
            is_primitive: false,
            from_expandable_connector: false,
            is_overconstrained: false,
            is_protected: false,
            oc_record_path: None,
            oc_eq_constraint_size: None,
        }
    }
}

#[cfg(test)]
mod variable_shape_contract_tests {
    use super::*;

    fn test_span() -> Span {
        Span::from_offsets(
            rumoca_core::SourceId::from_source_name("flat_variable_test.mo"),
            1,
            2,
        )
    }

    fn record_instance(name: &str, instance_id: InstanceId) -> RecordInstance {
        let component_ref = ComponentReference::construct(
            false,
            test_span(),
            vec![rumoca_core::ComponentRefPart {
                ident: name.to_string(),
                span: test_span(),
                subs: Vec::new(),
                def_id: DefId::new(3),
            }],
        )
        .expect("record fixture carries its declaration identity");
        RecordInstance {
            instance_id,
            component_ref,
            source_span: test_span(),
            effective_type_id: TypeId::new(9),
            type_name: "R".to_string(),
            type_def_id: DefId::new(4),
            dims: Vec::new(),
        }
    }

    #[test]
    fn flat_variable_shape_size_preserves_zero_sized_arrays() {
        let variable = Variable {
            name: VarName::new("x"),
            dims: vec![0, 3],
            ..Variable::empty_with_span(test_span())
        };

        assert_eq!(variable.shape_size(), Ok(0));
    }

    #[test]
    fn flat_variable_shape_contract_rejects_negative_dims() {
        let variable = Variable {
            name: VarName::new("x"),
            dims: vec![2, -1],
            ..Variable::empty_with_span(test_span())
        };

        assert_eq!(
            variable.validate_shape_contract(),
            Err(VariableShapeContractError::NegativeDimension {
                variable: VarName::new("x"),
                dimension: -1,
                span: test_span(),
            })
        );
    }

    #[test]
    fn flat_model_shape_contract_rejects_key_name_mismatch() {
        let mut model = Model::new();
        model.add_variable(
            VarName::new("key"),
            Variable {
                name: VarName::new("stored"),
                ..Variable::empty_with_span(test_span())
            },
        );

        assert_eq!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::VariableKeyNameMismatch {
                key: VarName::new("key"),
                name: VarName::new("stored"),
                span: test_span(),
            })
        );
    }

    #[test]
    fn add_function_assigns_stable_distinct_exposure_identities() {
        let mut model = Model::new();
        let mut a = Function::new("Pkg.A.f", test_span());
        a.instance_id = Some(FunctionInstanceId::new(99));
        let mut b = Function::new("Pkg.B.f", test_span());
        b.instance_id = Some(FunctionInstanceId::new(99));
        model.add_function(a);
        model.add_function(b);

        let a_id = model.functions[&VarName::new("Pkg.A.f")]
            .instance_id
            .expect("first exposure identity");
        let b_id = model.functions[&VarName::new("Pkg.B.f")]
            .instance_id
            .expect("second exposure identity");
        assert_ne!(a_id, b_id);

        model.add_function(Function::new("Pkg.A.f", test_span()));
        assert_eq!(
            model.functions[&VarName::new("Pkg.A.f")].instance_id,
            Some(a_id),
            "replacing an exposed definition must preserve its identity"
        );
    }

    #[test]
    fn flat_model_shape_contract_rejects_missing_function_instance_identity() {
        let mut model = Model::new();
        let function = Function::new("Pkg.f", test_span());
        model.functions.insert(function.name.clone(), function);

        assert_eq!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::MissingFunctionInstanceId {
                function: VarName::new("Pkg.f"),
                span: test_span(),
            })
        );
    }

    #[test]
    fn flat_model_shape_contract_rejects_duplicate_function_instance_identity() {
        let mut model = Model::new();
        for name in ["Pkg.A.f", "Pkg.B.f"] {
            let mut function = Function::new(name, test_span());
            function.instance_id = Some(FunctionInstanceId::new(7));
            model.functions.insert(function.name.clone(), function);
        }

        assert_eq!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::DuplicateFunctionInstanceId {
                instance_id: FunctionInstanceId::new(7),
                first: VarName::new("Pkg.A.f"),
                second: VarName::new("Pkg.B.f"),
                span: test_span(),
            })
        );
    }

    #[test]
    fn flat_model_shape_contract_rejects_duplicate_variable_instance_identity() {
        let span = Span::from_offsets(
            rumoca_core::SourceId::from_source_name("flat_instance_identity_test.mo"),
            1,
            2,
        );
        let mut model = Model::new();
        for name in ["first", "second"] {
            let mut variable = Variable::empty_with_span(span);
            variable.name = VarName::new(name);
            variable.instance_id = InstanceId::new(7);
            model.add_variable(variable.name.clone(), variable);
        }
        assert!(matches!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::DuplicateVariableInstanceId {
                instance_id,
                first,
                second,
                ..
            }) if instance_id == InstanceId::new(7)
                && first == VarName::new("first")
                && second == VarName::new("second")
        ));
    }

    #[test]
    fn flat_model_shape_contract_rejects_unset_variable_instance_identity() {
        let mut model = Model::new();
        let mut variable = Variable::empty_with_span(test_span());
        variable.name = VarName::new("x");
        model.add_variable(variable.name.clone(), variable);

        assert_eq!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::MissingVariableInstanceId {
                variable: VarName::new("x"),
                span: test_span(),
            })
        );
    }

    #[test]
    fn flat_model_shape_contract_rejects_unset_record_instance_identity() {
        let mut model = Model::new();
        model.record_instances.insert(
            VarName::new("r"),
            record_instance("r", InstanceId::default()),
        );

        assert_eq!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::MissingRecordInstanceId {
                record: VarName::new("r"),
                span: test_span(),
            })
        );
    }

    #[test]
    fn flat_model_shape_contract_rejects_duplicate_record_instance_identity() {
        let mut model = Model::new();
        for name in ["first", "second"] {
            model.record_instances.insert(
                VarName::new(name),
                record_instance(name, InstanceId::new(5)),
            );
        }

        assert_eq!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::DuplicateRecordInstanceId {
                instance_id: InstanceId::new(5),
                first: VarName::new("first"),
                second: VarName::new("second"),
                span: test_span(),
            })
        );
    }

    #[test]
    fn flat_model_shape_contract_accepts_allocated_variable_and_record_identities() {
        let mut model = Model::new();
        let mut variable = Variable::empty_with_span(test_span());
        variable.name = VarName::new("r.field");
        variable.instance_id = InstanceId::new(2);
        model.add_variable(variable.name.clone(), variable);
        model
            .record_instances
            .insert(VarName::new("r"), record_instance("r", InstanceId::new(1)));

        assert_eq!(model.validate_shape_contract(), Ok(()));
    }

    #[test]
    fn materialized_occurrences_extend_the_transferred_identity_space() {
        let mut model = Model::new();
        model.instance_relations.insert(
            InstanceId::new(4),
            InstanceRelation {
                owner: None,
                declaration: Some(DefId::new(1)),
                indices: Box::default(),
                kind: InstanceKind::Class,
            },
        );

        let first = model.materialize_instance(InstanceRelation {
            owner: Some(InstanceId::new(4)),
            declaration: Some(DefId::new(2)),
            indices: Box::default(),
            kind: InstanceKind::Materialized,
        });
        let second = model.materialize_instance(InstanceRelation {
            owner: Some(InstanceId::new(4)),
            declaration: Some(DefId::new(3)),
            indices: Box::default(),
            kind: InstanceKind::Materialized,
        });

        assert_eq!(first, InstanceId::new(5));
        assert_eq!(second, InstanceId::new(6));
        assert!(!first.is_unset() && !second.is_unset());
        assert_eq!(model.instance_relations.len(), 3);
        assert_eq!(
            model.instance_relations[&first].declaration,
            Some(DefId::new(2))
        );
    }

    #[test]
    fn materialized_occurrences_are_allocated_from_one_in_an_empty_graph() {
        let mut model = Model::new();

        let instance_id = model.materialize_instance(InstanceRelation {
            owner: None,
            declaration: Some(DefId::new(7)),
            indices: Box::default(),
            kind: InstanceKind::Materialized,
        });

        assert_eq!(instance_id, InstanceId::new(1));
        assert!(!instance_id.is_unset());
    }

    #[test]
    fn finalized_effective_identity_is_interned_from_the_complete_occurrence_shape() {
        let mut model = Model::new();
        let scalar_type = TypeId::new(10);
        model.effective_types.insert(
            scalar_type,
            EffectiveType::new(TypeId::new(3), TypeId::new(3), []).unwrap(),
        );

        let mut scalar = Variable::empty_with_span(test_span());
        scalar.instance_id = InstanceId::new(1);
        scalar.name = VarName::new("scalar");
        scalar.type_id = scalar_type;
        model.add_variable(scalar.name.clone(), scalar);

        let mut array = Variable::empty_with_span(test_span());
        array.instance_id = InstanceId::new(2);
        array.name = VarName::new("late_array");
        array.type_id = scalar_type;
        array.dims = vec![2];
        model.add_variable(array.name.clone(), array);

        assert!(matches!(
            model.validate(),
            Err(ModelShapeContractError::EffectiveTypeShapeMismatch { .. })
        ));
        model.finalize_effective_type_shapes().unwrap();

        let scalar = &model.variables[&VarName::new("scalar")];
        let array = &model.variables[&VarName::new("late_array")];
        assert_ne!(scalar.type_id, array.type_id);
        assert_eq!(model.effective_types[&array.type_id].dimensions(), [2]);
        assert_eq!(model.validate(), Ok(()));
    }

    #[test]
    fn flat_model_shape_contract_propagates_function_param_shape_errors() {
        let mut model = Model::new();
        let mut function = Function::new("Pkg.f", Span::DUMMY);
        let effective_type =
            rumoca_core::EffectiveType::new(TypeId::new(11), TypeId::new(1), vec![2])
                .expect("fixture type is valid");
        function.add_output(
            rumoca_core::FunctionParam::new("y", "Real", effective_type, test_span())
                .with_shape_expr(vec![Subscript::index(-1, test_span())]),
        );
        model.add_function(function);

        assert!(matches!(
            model.validate_shape_contract(),
            Err(ModelShapeContractError::Function(
                rumoca_core::FunctionShapeContractError::Param { .. }
            ))
        ));
    }
}

/// Typed origin for equations, replacing free-form string classification.
///
/// Each variant represents a specific equation source, enabling
/// pattern matching instead of `starts_with()` string checks.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum EquationOrigin {
    /// Equation from a component instance (e.g., `equation from resistor[1]`).
    ComponentEquation { component: String },
    /// Connection equality equation: `lhs = rhs` (MLS §9.2).
    Connection { lhs: String, rhs: String },
    /// Flow sum equation: `sum of signed flows = 0` (MLS §9.2).
    FlowSum { description: String },
    /// Unconnected flow variable set to zero (MLS §9.2).
    UnconnectedFlow { variable: String },
    /// Algorithm section from a component.
    Algorithm { component: String },
    /// Reinit equation (MLS §8.3.5).
    Reinit { state: String },
    /// When-clause assignment.
    WhenAssignment { target: String },
    /// Binding equation from variable declaration (MLS §4.4.1).
    Binding { variable: String },
}

impl std::fmt::Display for EquationOrigin {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            EquationOrigin::ComponentEquation { component } => {
                // Top-level model equations have no instance prefix; rendering
                // `equation from ` then reads as truncated, so name the source
                // plainly instead.
                if component.is_empty() {
                    write!(f, "top-level model equation")
                } else {
                    write!(f, "equation from {}", component)
                }
            }
            EquationOrigin::Connection { lhs, rhs } => {
                write!(f, "connection equation: {} = {}", lhs, rhs)
            }
            EquationOrigin::FlowSum { description } => {
                write!(f, "flow sum equation: {}", description)
            }
            EquationOrigin::UnconnectedFlow { variable } => {
                write!(f, "unconnected flow: {} = 0", variable)
            }
            EquationOrigin::Algorithm { component } => {
                write!(f, "algorithm from {}", component)
            }
            EquationOrigin::Reinit { state } => {
                write!(f, "reinit equation for {}", state)
            }
            EquationOrigin::WhenAssignment { target } => {
                write!(f, "when assignment for {}", target)
            }
            EquationOrigin::Binding { variable } => {
                write!(f, "binding equation for {}", variable)
            }
        }
    }
}

impl EquationOrigin {
    /// Get the component name if this is a component equation origin.
    pub fn component_name(&self) -> Option<&str> {
        match self {
            EquationOrigin::ComponentEquation { component } => Some(component),
            _ => None,
        }
    }

    /// Get the variable name if this is a binding equation origin.
    pub fn binding_variable(&self) -> Option<&str> {
        match self {
            EquationOrigin::Binding { variable } => Some(variable),
            _ => None,
        }
    }
}

fn default_equation_origin() -> EquationOrigin {
    EquationOrigin::ComponentEquation {
        component: String::new(),
    }
}

/// Equation in residual form: 0 = residual
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Equation {
    /// The residual expression (equation is: 0 = residual).
    pub residual: Expression,
    /// Source span for error reporting. Never loses source location.
    pub span: Span,
    /// Typed origin indicating where this equation came from.
    pub origin: EquationOrigin,
    /// Number of scalar equations this represents (MLS §8.4).
    /// For array equations like `x[n] = expr`, this is n.
    /// For scalar equations, this is 1.
    /// Used for balance checking per MLS §4.7.
    #[serde(default = "default_scalar_count")]
    pub scalar_count: usize,
    /// The component class equation this equation instantiates, when it came
    /// from one (see [`rumoca_core::ComponentOccurrence`]). Construction metadata for later
    /// phases, which carry it in their own IR; Flat dumps stay unchanged.
    #[serde(skip)]
    pub occurrence: Option<rumoca_core::ComponentOccurrence>,
}

/// Structured source equation family over an index domain.
///
/// Current Flat lowering still materializes deterministic scalar views in
/// `Model::equations` or `Model::initial_equations`; this family is the
/// authoritative source grouping for later structured lowering.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct StructuredEquationFamily {
    /// Compact index domain in source binder declaration order.
    pub domain: StructuredIndexDomain,
    /// First equation index in the corresponding flat equation vector.
    #[serde(default)]
    pub first_equation_index: usize,
    /// Uniform scalar-view equation count emitted by each domain point.
    ///
    /// A structured family is retained only when this count is uniform, keeping
    /// its metadata independent of domain cardinality.
    pub equations_per_point: usize,
    /// Source span for diagnostics.
    pub span: Span,
    /// Typed origin for traceability.
    pub origin: EquationOrigin,
    /// Family-native classification: present when this family is a regular
    /// elementwise stencil whose array accesses are all affine in the binders,
    /// carrying the per-access stride table the Solve-IR lowering needs to build
    /// a compact `AffineStencil` without materializing one row per index tuple.
    /// `None` means the family is materialized the historical (scalar) way.
    #[serde(default)]
    pub regular: Option<RegularForFamily>,
    /// The family's canonical comprehension body, captured by flatten before the
    /// loop is expanded. When present, downstream phases read the template directly
    /// (printing it as a `for`-comprehension, deriving strides, building a compact
    /// kernel) instead of reconstructing it from materialized corner cells. `None`
    /// for families flattened before this representation existed. See
    /// [`rumoca_core::ComprehensionTemplate`].
    #[serde(default)]
    pub template: Option<ComprehensionTemplate>,
    /// Whether the interior cells' scalar bodies are materialized in the equation
    /// vector, and when they are not, which construction owns the family's body.
    /// A family flattened with `FlattenOptions::materialize_structured_families =
    /// false` keeps full bodies only in its corner cells (base + one neighbor per
    /// binder); every other cell is a placeholder that no consumer may read.
    #[serde(default)]
    pub interiors: FamilyInteriors,
}

/// Which owner reads a structured family's body (SPEC_0043 §6c).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum FamilyInteriors {
    /// Every cell carries its full body; the scalar rows are authoritative.
    #[default]
    Materialized,
    /// A regular state-derivative family: Solve rebuilds its stencil from the
    /// corner cells.
    StateDerivative,
    /// A proven parameter-variability assignment: the DAE promotes the array
    /// array-natively from the template.
    ParameterAssignment,
    /// A continuous algebraic residual family: the DAE lowers it from the
    /// template as one continuous structured owner.
    ContinuousAlgebraic,
}

impl FamilyInteriors {
    #[must_use]
    pub const fn materialized(self) -> bool {
        matches!(self, Self::Materialized)
    }
}

impl StructuredEquationFamily {
    /// Whether every cell carries its full body.
    #[must_use]
    pub const fn interiors_materialized(&self) -> bool {
        self.interiors.materialized()
    }

    /// The flat equation rows this family's materialized interior occupies.
    ///
    /// A template projected row-major (an array equation `x = e` over its
    /// element domain) materializes as its `equations_per_point` whole rows; a
    /// binder-prefix projection materializes one row block per prefix point;
    /// every other family materializes `equations_per_point` rows per domain
    /// point. `None` when the count overflows or the domain is invalid.
    pub fn materialized_rows(&self) -> Option<std::ops::Range<usize>> {
        let points = self.domain.scalar_count().ok()?;
        let count = match self.template.as_ref().map(|template| template.scalar_view) {
            Some(rumoca_core::ComprehensionScalarView::RowMajorProjection) => {
                self.equations_per_point
            }
            Some(rumoca_core::ComprehensionScalarView::BinderPrefixProjection { binder_count }) => {
                let extents = self.domain.extents().ok()?;
                extents
                    .get(..usize::try_from(binder_count).ok()?)?
                    .iter()
                    .try_fold(self.equations_per_point, |count, extent| {
                        count.checked_mul(*extent)
                    })?
            }
            Some(rumoca_core::ComprehensionScalarView::BinderSubstitution) | None => {
                points.checked_mul(self.equations_per_point)?
            }
        };
        Some(self.first_equation_index..self.first_equation_index.checked_add(count)?)
    }
}

/// Default scalar count for equations (1 for serde deserialization).
fn default_scalar_count() -> usize {
    1
}

impl Equation {
    /// Create a new flat equation with span information.
    pub fn new(residual: Expression, span: Span, origin: EquationOrigin) -> Self {
        Self {
            residual,
            span,
            origin,
            scalar_count: 1,
            occurrence: None,
        }
    }

    /// Create a new flat equation with explicit scalar count for array equations.
    pub fn new_array(
        residual: Expression,
        span: Span,
        origin: EquationOrigin,
        scalar_count: usize,
    ) -> Self {
        Self {
            residual,
            span,
            origin,
            scalar_count,
            occurrence: None,
        }
    }
}

/// Runtime assertion equation preserved from `equation` / `initial equation` sections.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AssertEquation {
    /// Assertion condition expression.
    pub condition: Expression,
    /// Assertion message expression.
    pub message: Expression,
    /// Optional assertion level expression.
    pub level: Option<Expression>,
    /// Source span for diagnostics and traceability.
    pub span: Span,
    /// Typed origin for scoped parameter/constant substitution.
    #[serde(default = "default_equation_origin")]
    pub origin: EquationOrigin,
    /// The condition is a call to a function without a Boolean result, written
    /// as a function-call equation (MLS §8.3) and kept so the function, and
    /// the assertions in it, are evaluated. Flatten replaces such a condition
    /// with a call to a generated Boolean function that calls the function and
    /// returns true, and keeps this flag. ToDAE evaluates the call where it can
    /// replay the function's checks; otherwise it drops this assertion and
    /// reports the call as not evaluated.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub evaluated_call: bool,
}

impl AssertEquation {
    /// Create a new flat assertion equation.
    pub fn new(
        condition: Expression,
        message: Expression,
        level: Option<Expression>,
        span: Span,
        origin: EquationOrigin,
    ) -> Self {
        Self {
            condition,
            message,
            level,
            span,
            origin,
            evaluated_call: false,
        }
    }

    /// Holds only where `guard` does: the condition becomes
    /// `if guard then condition else true` (an assertion written in an
    /// if-equation's branch, MLS §8.3.4). An if-expression evaluates only the
    /// arm it selects, so a condition that calls a function (an evaluated
    /// call, whose function asserts) is not evaluated where its branch is
    /// not taken; `not guard or condition` would let it be. An evaluated call
    /// keeps its call as the selected arm, where
    /// [`Self::asserting_call_parts`] finds it.
    pub fn guarded_by(mut self, guard: Expression) -> Self {
        let span = self.span;
        let condition = std::mem::replace(&mut self.condition, Expression::Empty { span });
        self.condition = Expression::If {
            branches: vec![(guard, condition)],
            else_branch: Box::new(Expression::Literal {
                value: rumoca_core::Literal::Boolean(true),
                span,
            }),
            span,
        };
        self
    }

    /// An evaluated call's guard (None when it holds everywhere) and its
    /// call: the condition is the call, or `if guard then call else true`.
    pub fn asserting_call_parts(&self) -> Option<(Option<&Expression>, &Expression)> {
        if !self.evaluated_call {
            return None;
        }
        match &self.condition {
            call @ Expression::FunctionCall { .. } => Some((None, call)),
            Expression::If {
                branches,
                else_branch,
                ..
            } => match (branches.as_slice(), else_branch.as_ref()) {
                (
                    [(guard, call @ Expression::FunctionCall { .. })],
                    Expression::Literal {
                        value: rumoca_core::Literal::Boolean(true),
                        ..
                    },
                ) => Some((Some(guard), call)),
                _ => None,
            },
            _ => None,
        }
    }

    /// The call of an evaluated-call assertion, to be rewritten in place.
    pub fn asserting_call_mut(&mut self) -> Option<&mut Expression> {
        if self.asserting_call_parts()?.0.is_none() {
            return Some(&mut self.condition);
        }
        match &mut self.condition {
            Expression::If { branches, .. } => branches.first_mut().map(|(_, call)| call),
            _ => None,
        }
    }
}

/// Algorithm section with preserved structure (SPEC_0007 / MLS §11).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Algorithm {
    /// The statements in this algorithm section.
    pub statements: Vec<Statement>,
    /// Output variables (left-hand side variables).
    pub outputs: Vec<Reference>,
    /// Source span for error reporting. Never loses source location.
    pub span: Span,
    /// Human-readable origin description (for debugging).
    pub origin: String,
}

impl Algorithm {
    /// Create a new flat algorithm with span information.
    pub fn new(statements: Vec<Statement>, span: Span, origin: impl Into<String>) -> Self {
        Self {
            statements,
            outputs: Vec::new(),
            span,
            origin: origin.into(),
        }
    }
}

/// What a structural parameter read fixes at translation (SPEC_0040 DAE-C22).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum StructuralParameterUse {
    /// A guard selecting between structurally different branches (MLS §8.3.4).
    BranchSelection,
    /// A declared array dimension (MLS §10.1).
    ArrayDimension,
    /// A for-equation range (MLS §8.3.3).
    ForRange,
    /// A function call argument a declared input or output dimension of the
    /// callee reads, which fixes the call's argument or result shape at
    /// translation (MLS §10.1, §12.2).
    SpecializationArgument,
    /// A when-equation's selected left-hand coordinate (MLS §8.3.5.3).
    WhenTargetSubscript,
    /// An exact current discrete-value predecessor selected at translation.
    DiscreteDependencySubscript,
}

/// One flatten use that evaluated parameter values at translation
/// (SPEC_0040 DAE-C22): a branch selection, an array dimension, or a
/// for-equation range.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ParameterBranchSelection {
    /// The selected if-equation, the declaration, or the for-equation.
    pub span: Span,
    /// The structural use the read parameters fix.
    pub kind: StructuralParameterUse,
    /// Per component reference its evaluated conditions read, the flat names
    /// it can denote, the innermost enclosing scope first.
    pub references: Vec<Vec<String>>,
}

impl ParameterBranchSelection {
    /// For each reference the evaluated conditions read, the innermost flat
    /// name `model` declares.
    pub fn declared_references<'a>(
        &'a self,
        model: &'a Model,
    ) -> impl Iterator<Item = VarName> + 'a {
        self.references.iter().filter_map(|candidates| {
            candidates
                .iter()
                .map(|candidate| VarName::new(candidate.as_str()))
                .find(|name| model.variables.contains_key(name))
        })
    }
}
