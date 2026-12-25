//! This module defines the Abstract Syntax Tree (AST) and Intermediate Representation (IR)
//! structures for a custom language or model representation. It provides a comprehensive set
//! of data structures to represent various components, expressions, equations, and statements
//! in the language. The module also includes serialization and deserialization support via
//! `serde` and custom implementations of `Debug` and `Display` traits for better debugging
//! and formatting.
//!
//! # Key Structures
//!
//! - **Location**: Represents the location of a token or element in the source file, including
//!   line and column numbers.
//! - **Token**: Represents a lexical token with its text, location, type, and number.
//! - **Name**: Represents a hierarchical name composed of multiple tokens.
//! - **StoredDefinition**: Represents a collection of class definitions and an optional
//!   "within" clause.
//! - **Component**: Represents a component with its name, type, variability, causality,
//!   connection, description, and initial value.
//! - **ClassDef**: Represents a class definition with its name, components, equations,
//!   and algorithms.
//! - **ComponentReference**: Represents a reference to a component, including its parts and
//!   optional subscripts.
//! - **Equation**: Represents various types of equations, such as simple equations, connect
//!   equations, and conditional equations.
//! - **Expression**: Represents various types of expressions, including binary, unary,
//!   terminal, and function call expressions.
//! - **Statement**: Represents various types of statements, such as assignments, loops, and
//!   function calls.
//!
//! # Enums
//!
//! - **OpBinary**: Represents binary operators like addition, subtraction, multiplication, etc.
//! - **OpUnary**: Represents unary operators like negation and logical NOT.
//! - **TerminalType**: Represents the type of a terminal expression, such as real, integer,
//!   string, or boolean.
//! - **Variability**: Represents the variability of a component (e.g., constant, discrete,
//!   parameter).
//! - **Connection**: Represents the connection type of a component (e.g., flow, stream).
//! - **Causality**: Represents the causality of a component (e.g., input, output).
//!
//! This module is designed to be extensible and serves as the foundation for parsing,
//! analyzing, and generating code for the custom language or model representation.

mod component_modifications;
mod component_provenance;
pub mod declared_constants;
mod external_object;
pub mod instance;
mod lexical_names;
mod modelica;
mod predefined;
pub use component_modifications::{DeriveResult, ModificationDeriveError};
mod modification_merge;
pub use modification_merge::{ClassifyNested, MergeRefusal, NestedArguments};
mod nodes;
mod operator_record;
pub mod scope;
mod scope_view;
mod semantic_identity;
mod source_identity;
pub mod state_machines;
pub mod types;
pub mod visitor;

use indexmap::{IndexMap, IndexSet};
use rumoca_core::{
    BUILTIN_TYPES, Causality, ClassType, ComponentPath, DefId, Location, OpBinary, OpUnary,
    ScopeId, Span, StateSelect, Token, TypeId, Variability, visit_top_level_path_segments,
};
use rustc_hash::{FxHashMap, FxHashSet};
use serde::{Deserialize, Serialize};
use std::sync::Arc;
use std::{fmt::Debug, fmt::Display};

pub use visitor::{
    ComponentReferenceContext, ExpressionContext, ExpressionTransformer, FunctionCallContext,
    NameContext, SubscriptContext, TypeNameContext, VisitScope, Visitor, collect_component_refs,
    contains_component_ref, contains_function_call, expression_component_path,
    walk_class_def_default, walk_component_default, walk_component_reference_default,
    walk_equation_default, walk_expression_default, walk_extend_default, walk_statement_default,
};

pub type AstIndexMap<K, V> = IndexMap<K, V, rustc_hash::FxBuildHasher>;

pub use component_provenance::{ComponentProvenance, ModifierProvenance, ParameterProvenance};
pub use declared_constants::DeclaredConstants;
pub use external_object::{
    ExternalObjectLifecycle, ExternalObjectLifecycleError, ExternalObjectLifecycleRole,
};
pub use lexical_names::{MemberDefIds, PackageAliases};
pub use nodes::*;
pub use operator_record::{
    CONSTRUCTOR_OPERATOR, declared_record_constructors, is_field_identity_constructor,
};
pub use predefined::{PredefinedIds, PredefinedIntrinsicIds};
pub use semantic_identity::{
    classes_are_semantically_compatible, components_are_semantically_compatible,
};

// Re-export key types from submodules
pub use instance::{
    ClassInstanceData, ClassOverride, ClassOverrideMap, InstanceBranchSelection,
    InstanceConnection, InstanceConnectionEndpoint, InstanceConnectionFamily, InstanceData,
    InstanceEquation, InstanceOverlay, InstanceStatement, InstancedTree, ModificationEnvironment,
    ModificationValue, QualifiedName, RecordConstructorInput, RecordConstructorTable,
};
pub use scope::{Import as ScopeImport, InheritedMember, Scope, ScopeKind, ScopeTree};
pub use scope_view::{
    BodyId, ClassPaths, InstanceScopePaths, ScopePaths, SourceScope, UnknownScope, scope_path,
};
pub use state_machines::{State, StateMachine, StateMachineState, StateMachines, Transition};
pub use types::{
    ArrayType, BuiltinType, ClassKind, ClassType as TypeClassType, EnumerationType, FunctionType,
    Interface, InterfaceCausality, InterfaceElement, InterfacePrefixes, InterfaceVariability, Type,
    TypeAlias, TypeTable,
};

/// MLS §5.6: Class Tree - represents the syntactic information from class definitions.
///
/// The ClassTree combines:
/// - The parsed class definitions (StoredDefinition)
/// - The type table (all types in the compilation unit)
/// - The scope tree (for name lookup)
/// - The def_map (DefId → qualified name for O(1) resolved definition lookup)
/// - The name_map (qualified name → DefId for O(1) resolved definition lookup)
///
/// This is the primary IR produced by parsing + semantic analysis.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ClassTree {
    /// The parsed class definitions.
    pub definitions: StoredDefinition,
    /// All types in the compilation unit.
    pub type_table: TypeTable,
    /// Scope tree for name lookup.
    pub scope_tree: ScopeTree,
    /// Map from DefId to qualified name (e.g., "Package.SubPackage.Model").
    /// Populated during the resolve phase for O(1) resolved definition lookup.
    pub def_map: DefMap,
    /// Inverse map from qualified name to DefId for O(1) resolved definition lookup.
    /// This includes non-class definitions such as components.
    /// Populated during the resolve phase alongside def_map.
    pub name_map: AstIndexMap<String, DefId>,
    /// Each class scope's declaring class. Populated during resolve so later
    /// phases walk enclosing classes through the scope tree instead of
    /// re-parsing qualified names.
    #[serde(default)]
    pub scope_to_class: AstIndexMap<ScopeId, DefId>,
    /// Source map for mapping file names to SourceIds.
    /// Populated during session build for multi-file diagnostics.
    #[serde(default)]
    pub source_map: rumoca_core::SourceMap,
}

/// Each resolved definition's qualified name, by `DefId`, with an index of
/// the definitions by the last segment of their name.
///
/// The map reads as an `AstIndexMap`. It changes only through
/// [`DefMap::insert`] or by replacing the whole value, and both drop the
/// index, so the index cannot fall behind the map. The index is built on the
/// first leaf lookup after a change: resolve publishes the map once, so in a
/// compile it is built once, and a lookup costs the same however large the
/// library is.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
#[serde(transparent)]
pub struct DefMap {
    names: AstIndexMap<DefId, String>,
    #[serde(skip)]
    by_leaf: std::sync::OnceLock<FxHashMap<String, Vec<DefId>>>,
}

impl DefMap {
    /// Set `def_id`'s qualified name, returning the name it replaces.
    pub fn insert(&mut self, def_id: DefId, name: String) -> Option<String> {
        self.by_leaf = std::sync::OnceLock::new();
        self.names.insert(def_id, name)
    }

    /// The definitions whose qualified name ends in the top-level segment
    /// `leaf` (`a.b[c.d]` ends in `b[c.d]`; empty segments are skipped), in
    /// map order.
    pub fn with_leaf_name(&self, leaf: &str) -> &[DefId] {
        let index = self.by_leaf.get_or_init(|| leaf_name_index(&self.names));
        index.get(leaf).map_or(&[], Vec::as_slice)
    }
}

/// `names`' definitions by the last top-level segment of their name.
fn leaf_name_index(names: &AstIndexMap<DefId, String>) -> FxHashMap<String, Vec<DefId>> {
    let mut index: FxHashMap<String, Vec<DefId>> = FxHashMap::default();
    for (def_id, qualified) in names {
        if let Some(last) = last_top_level_segment(qualified) {
            index.entry(last.to_string()).or_default().push(*def_id);
        }
    }
    index
}

/// The last non-empty top-level segment of `path`.
fn last_top_level_segment(path: &str) -> Option<&str> {
    let mut last = None;
    rumoca_core::visit_top_level_path_segments(path, |segment| last = Some(segment));
    last
}

impl From<AstIndexMap<DefId, String>> for DefMap {
    fn from(names: AstIndexMap<DefId, String>) -> Self {
        Self {
            names,
            by_leaf: std::sync::OnceLock::new(),
        }
    }
}

impl std::ops::Deref for DefMap {
    type Target = AstIndexMap<DefId, String>;

    fn deref(&self) -> &Self::Target {
        &self.names
    }
}

impl<'a> IntoIterator for &'a DefMap {
    type Item = (&'a DefId, &'a String);
    type IntoIter = indexmap::map::Iter<'a, DefId, String>;

    fn into_iter(self) -> Self::IntoIter {
        self.names.iter()
    }
}

impl ClassTree {
    /// Create a new empty class tree.
    pub fn new() -> Self {
        Self {
            definitions: StoredDefinition::default(),
            type_table: TypeTable::new(),
            scope_tree: ScopeTree::new(),
            def_map: DefMap::default(),
            name_map: AstIndexMap::default(),
            scope_to_class: AstIndexMap::default(),
            source_map: rumoca_core::SourceMap::new(),
        }
    }

    /// Qualified names of the classes enclosing `scope` (innermost first),
    /// walked through the scope tree. This is the structured replacement for
    /// re-parsing a qualified name into its enclosing scopes.
    pub fn enclosing_class_names_from(&self, scope: ScopeId) -> impl Iterator<Item = &str> {
        std::iter::successors(Some(scope), |current| self.scope_tree.parent(*current))
            .filter_map(|current| self.scope_to_class.get(&current))
            .filter_map(|class_def_id| self.def_map.get(class_def_id))
            .map(String::as_str)
    }

    /// Qualified names of the classes strictly enclosing `qualified_name`
    /// (innermost first), walked through the scope tree.
    pub fn enclosing_class_names_of(&self, qualified_name: &str) -> impl Iterator<Item = &str> {
        self.get_class_by_qualified_name(qualified_name)
            .and_then(|class| class.scope_id)
            .and_then(|scope| self.scope_tree.parent(scope))
            .into_iter()
            .flat_map(|enclosing| self.enclosing_class_names_from(enclosing))
    }

    /// Create a class tree from a parsed StoredDefinition.
    pub fn from_parsed(definitions: StoredDefinition) -> Self {
        Self {
            definitions,
            type_table: TypeTable::new(),
            scope_tree: ScopeTree::new(),
            def_map: DefMap::default(),
            name_map: AstIndexMap::default(),
            scope_to_class: AstIndexMap::default(),
            source_map: rumoca_core::SourceMap::new(),
        }
    }

    /// Look up a DefId by its qualified name (e.g., "Package.Model").
    ///
    /// This uses the name_map (populated during resolve phase) for O(1) lookup.
    /// Returns None if the name is not found.
    pub fn get_def_id_by_name(&self, name: &str) -> Option<DefId> {
        self.name_map.get(name).copied()
    }

    /// Look up a class definition by its DefId.
    ///
    /// For repeated lookups, build a `ClassDefIndex` once with
    /// `ClassDefIndex::from_tree` and query that instead.
    ///
    /// Returns None if the DefId is not in the map or the class cannot be found.
    pub fn get_class_by_def_id(&self, def_id: DefId) -> Option<&ClassDef> {
        let qualified_name = self.def_map.get(&def_id)?;
        self.get_class_by_qualified_name(qualified_name)
    }

    /// Look up a class definition by its qualified name (e.g., "Package.Model").
    ///
    /// Navigates the nested class structure following the dotted path.
    pub fn get_class_by_qualified_name(&self, qualified_name: &str) -> Option<&ClassDef> {
        let mut current: Option<&ClassDef> = None;
        let mut failed = false;
        visit_top_level_path_segments(qualified_name, |segment| {
            if failed {
                return;
            }
            current = match current {
                Some(class_def) => class_def.classes.get(segment),
                None => self.definitions.classes.get(segment),
            };
            failed = current.is_none();
        });

        current.filter(|_| !failed)
    }
}

/// Borrowed index from resolved class `DefId` to class definition.
///
/// `ClassTree` owns nested `ClassDef` values, so it cannot store references to
/// itself. Build this short-lived view once in hot semantic passes that already
/// carry resolved `DefId`s and need repeated class-body access.
pub struct ClassDefIndex<'tree> {
    classes: FxHashMap<DefId, &'tree ClassDef>,
    qualified_name_def_ids: FxHashMap<String, DefId>,
    qualified_names: FxHashMap<DefId, String>,
    parent_classes: FxHashMap<DefId, DefId>,
    local_names: FxHashMap<DefId, &'tree str>,
    builtin_def_ids: FxHashSet<DefId>,
    external_object_def_id: Option<DefId>,
    external_object_owner_def_ids: FxHashSet<DefId>,
    tree: &'tree ClassTree,
    declared_constants: std::sync::OnceLock<DeclaredConstants>,
    predefined: PredefinedIds,
    lexical_names: lexical_names::LexicalNames,
}

impl<'tree> ClassDefIndex<'tree> {
    pub fn from_tree(tree: &'tree ClassTree) -> Self {
        let mut index = Self {
            classes: FxHashMap::default(),
            qualified_name_def_ids: FxHashMap::default(),
            qualified_names: FxHashMap::default(),
            parent_classes: FxHashMap::default(),
            local_names: FxHashMap::default(),
            builtin_def_ids: BUILTIN_TYPES
                .iter()
                .filter_map(|name| {
                    tree.scope_tree
                        .predefined_member(&ComponentPath::from_flat_path(name))
                })
                .collect(),
            external_object_def_id: tree
                .scope_tree
                .predefined_member(&ComponentPath::from_flat_path("ExternalObject")),
            external_object_owner_def_ids: FxHashSet::default(),
            tree,
            declared_constants: std::sync::OnceLock::new(),
            predefined: PredefinedIds::from_tree(tree),
            lexical_names: lexical_names::LexicalNames::default(),
        };
        for class_def in tree.definitions.classes.values() {
            index.insert_class_tree(class_def, None, None);
        }
        for (qualified_name, def_id) in &tree.name_map {
            if index.classes.contains_key(def_id) {
                index
                    .qualified_name_def_ids
                    .insert(qualified_name.clone(), *def_id);
            }
        }
        for (def_id, qualified_name) in &tree.def_map {
            if index.classes.contains_key(def_id) {
                index
                    .qualified_name_def_ids
                    .insert(qualified_name.clone(), *def_id);
                index
                    .qualified_names
                    .entry(*def_id)
                    .or_insert_with(|| qualified_name.clone());
            }
        }
        if let Some(external_object_def_id) = index.external_object_def_id {
            index.external_object_owner_def_ids =
                external_object_descendants(&index.classes, external_object_def_id);
        }
        index
    }

    /// The declarations of Modelica's predefined names in this tree.
    pub fn predefined(&self) -> &PredefinedIds {
        &self.predefined
    }

    /// The fixed constant declarations of the tree, indexed on first use.
    pub fn declared_constants(&self) -> &DeclaredConstants {
        self.declared_constants
            .get_or_init(|| DeclaredConstants::from_tree(self.tree))
    }

    /// Every component declaration of the indexed classes, by its `DefId`.
    /// Builds the map on each call; a caller with repeated lookups keeps it.
    pub fn component_declarations(&self) -> FxHashMap<DefId, &'tree Component> {
        self.classes
            .values()
            .flat_map(|class| class.components.values())
            .filter_map(|component| Some((component.def_id?, component)))
            .collect()
    }

    pub fn get(&self, def_id: DefId) -> Option<&'tree ClassDef> {
        self.classes.get(&def_id).copied()
    }

    pub fn def_ids(&self) -> impl Iterator<Item = DefId> + '_ {
        self.classes.keys().copied()
    }

    pub fn get_by_qualified_name(&self, qualified_name: &str) -> Option<&'tree ClassDef> {
        self.qualified_name_def_ids
            .get(qualified_name)
            .and_then(|def_id| self.get(*def_id))
    }

    pub fn def_id_by_qualified_name(&self, qualified_name: &str) -> Option<DefId> {
        self.qualified_name_def_ids.get(qualified_name).copied()
    }

    pub fn qualified_name(&self, def_id: DefId) -> Option<&str> {
        self.qualified_names.get(&def_id).map(String::as_str)
    }

    pub fn parent_def_id(&self, def_id: DefId) -> Option<DefId> {
        self.parent_classes.get(&def_id).copied()
    }

    pub fn local_name(&self, def_id: DefId) -> Option<&str> {
        self.local_names.get(&def_id).copied()
    }

    pub fn def_ancestry(&self, def_id: DefId) -> Vec<DefId> {
        let mut chain = Vec::new();
        let mut current = Some(def_id);
        while let Some(id) = current {
            chain.push(id);
            current = self.parent_def_id(id);
        }
        chain.reverse();
        chain
    }

    /// Prove MLS §6.3.1 transitive non-replaceability for an exact class-name
    /// exposure path.
    ///
    /// Every written/restated path segment and every declaration in that
    /// segment's owning ancestry must be non-replaceable. A long class proves
    /// that fact directly; only a short class definition additionally depends
    /// on the class reference on the right-hand side of its alias. Missing
    /// identities, unresolved short aliases, and alias cycles cannot mint the
    /// proof.
    pub fn proves_transitively_non_replaceable_path(
        &self,
        path: impl IntoIterator<Item = DefId>,
    ) -> bool {
        let mut proven = FxHashMap::default();
        let mut active = FxHashSet::default();
        path.into_iter().all(|def_id| {
            prove_transitively_non_replaceable_reference(self, def_id, &mut proven, &mut active)
        })
    }

    /// Prove that a function-call exposure path selects one function at
    /// translation time: every enclosing segment is transitively
    /// non-replaceable (MLS 3.7 §6.3.1) or is a replaceable package alias
    /// (`replaceable package Medium = A`) whose enclosing classes are
    /// transitively non-replaceable and whose right-hand side is, so the
    /// selection (MLS §7.3: the declared class or a redeclaration that
    /// flattening resolves to an exact function instance) fixes the package.
    /// The last segment, the function, is the member that fixed class
    /// selects, even when the function is declared `replaceable` there. A
    /// long function needs nothing more; a short function alias must name a
    /// transitively non-replaceable class. This is the documented SPEC_0022
    /// FUNC-026 extension for MLS §12.4.6 vectorized calls through a selected
    /// package.
    pub fn proves_selected_function_path(&self, path: impl IntoIterator<Item = DefId>) -> bool {
        let path = path.into_iter().collect::<Vec<_>>();
        let Some((function, prefix)) = path.split_last() else {
            return false;
        };
        let mut proven = FxHashMap::default();
        let mut active = FxHashSet::default();
        let prefix_proven = prefix.iter().all(|def_id| {
            prove_transitively_non_replaceable_reference(self, *def_id, &mut proven, &mut active)
                || prove_selected_package_alias(self, *def_id, &mut proven, &mut active)
        });
        let Some(class) = self.get(*function) else {
            return false;
        };
        prefix_proven
            && !prefix.is_empty()
            && class.class_type == rumoca_core::ClassType::Function
            && (class.end_name_token.is_some()
                || class.extends.len() == 1
                    && class.extends[0].base_def_id.is_some_and(|base| {
                        prove_transitively_non_replaceable_reference(
                            self,
                            base,
                            &mut proven,
                            &mut active,
                        )
                    }))
    }

    fn insert_class_tree(
        &mut self,
        class_def: &'tree ClassDef,
        parent_def_id: Option<DefId>,
        parent_qualified_name: Option<&str>,
    ) {
        let qualified_name = match parent_qualified_name {
            Some(parent) if !parent.is_empty() => {
                format!("{parent}.{}", class_def.name.text.as_ref())
            }
            Some(_) | None => class_def.name.text.to_string(),
        };
        if let Some(def_id) = class_def.def_id {
            self.classes.insert(def_id, class_def);
            self.local_names
                .insert(def_id, class_def.name.text.as_ref());
            self.qualified_name_def_ids
                .entry(qualified_name.clone())
                .or_insert(def_id);
            self.qualified_names
                .entry(def_id)
                .or_insert_with(|| qualified_name.clone());
            if let Some(parent_def_id) = parent_def_id {
                self.parent_classes.insert(def_id, parent_def_id);
            }
        }
        let child_parent_def_id = class_def.def_id.or(parent_def_id);
        let child_parent_qualified_name = if class_def.def_id.is_some() {
            Some(qualified_name.as_str())
        } else {
            parent_qualified_name
        };
        if let Some(parent_def_id) = child_parent_def_id {
            self.parent_classes.extend(
                class_def
                    .components
                    .values()
                    .filter_map(|component| component.def_id.map(|def_id| (def_id, parent_def_id))),
            );
        }
        for (name, component) in &class_def.components {
            if let Some(component_def_id) = component.def_id {
                self.local_names.insert(component_def_id, name.as_str());
            }
        }
        for nested in class_def.classes.values() {
            self.insert_class_tree(nested, child_parent_def_id, child_parent_qualified_name);
        }
    }
}

/// A replaceable package alias is selected at translation when every class
/// enclosing it is transitively non-replaceable and its right-hand side
/// (`replaceable package Medium = A`) is a transitively non-replaceable
/// class reference: the declared selection, or the redeclaration flattening
/// resolves, then names one package.
fn prove_selected_package_alias(
    index: &ClassDefIndex<'_>,
    def_id: DefId,
    proven: &mut FxHashMap<DefId, bool>,
    active: &mut FxHashSet<DefId>,
) -> bool {
    let ancestry = index.def_ancestry(def_id);
    let Some((alias, enclosing)) = ancestry.split_last() else {
        return false;
    };
    let Some(class) = index.get(*alias) else {
        return false;
    };
    class.is_replaceable
        && class.class_type == rumoca_core::ClassType::Package
        && class.end_name_token.is_none()
        && class.extends.len() == 1
        && enclosing
            .iter()
            .all(|part| prove_transitively_non_replaceable_definition(index, *part, proven, active))
        && class.extends[0].base_def_id.is_some_and(|base| {
            prove_transitively_non_replaceable_reference(index, base, proven, active)
        })
}

fn prove_transitively_non_replaceable_reference(
    index: &ClassDefIndex<'_>,
    def_id: DefId,
    proven: &mut FxHashMap<DefId, bool>,
    active: &mut FxHashSet<DefId>,
) -> bool {
    index
        .def_ancestry(def_id)
        .into_iter()
        .all(|part| prove_transitively_non_replaceable_definition(index, part, proven, active))
}

fn prove_transitively_non_replaceable_definition(
    index: &ClassDefIndex<'_>,
    def_id: DefId,
    proven: &mut FxHashMap<DefId, bool>,
    active: &mut FxHashSet<DefId>,
) -> bool {
    if let Some(result) = proven.get(&def_id) {
        return *result;
    }
    let Some(class) = index.get(def_id) else {
        proven.insert(def_id, false);
        return false;
    };
    if class.is_replaceable {
        proven.insert(def_id, false);
        return false;
    }

    // `end_name_token` is the AST's source-form discriminator: long classes
    // have an `end Name`, while short definitions do not. MLS §6.3.1 makes
    // ordinary `extends` irrelevant to a long class's own non-replaceability;
    // recursively proving the base is required only for `class A = P.B` and
    // the other short alias forms represented by their single extends edge.
    let result = if class.end_name_token.is_some() || class.extends.is_empty() {
        true
    } else if class.extends.len() != 1 || !active.insert(def_id) {
        false
    } else {
        let result = class.extends[0].base_def_id.is_some_and(|base| {
            prove_transitively_non_replaceable_reference(index, base, proven, active)
        });
        active.remove(&def_id);
        result
    };
    proven.insert(def_id, result);
    result
}

#[cfg(test)]
mod transitive_nonreplaceability_tests {
    use super::*;

    fn token(text: &str) -> Token {
        Token {
            text: Arc::from(text),
            ..Token::default()
        }
    }

    fn long_class(name: &str, def_id: DefId) -> ClassDef {
        let name = token(name);
        ClassDef {
            def_id: Some(def_id),
            name: name.clone(),
            end_name_token: Some(name),
            ..ClassDef::default()
        }
    }

    fn short_alias(name: &str, def_id: DefId, base_def_id: Option<DefId>) -> ClassDef {
        ClassDef {
            def_id: Some(def_id),
            name: token(name),
            extends: vec![Extend {
                base_name: Name::from_string("Base"),
                base_def_id,
                ..Extend::default()
            }],
            ..ClassDef::default()
        }
    }

    fn index(classes: impl IntoIterator<Item = (String, ClassDef)>) -> ClassTree {
        let mut tree = ClassTree::new();
        tree.definitions.classes.extend(classes);
        tree
    }

    #[test]
    fn long_class_extending_a_lexical_descendant_is_nonreplaceable() {
        let modelica_id = DefId::new(91_001);
        let icons_id = DefId::new(91_002);
        let package_id = DefId::new(91_003);
        let package = long_class("Package", package_id);
        let mut icons = long_class("Icons", icons_id);
        icons.classes.insert("Package".to_string(), package);
        let mut modelica = long_class("Modelica", modelica_id);
        modelica.extends.push(Extend {
            base_name: Name::from_string("Modelica.Icons.Package"),
            base_def_id: Some(package_id),
            ..Extend::default()
        });
        modelica.classes.insert("Icons".to_string(), icons);
        let tree = index([("Modelica".to_string(), modelica)]);
        let index = ClassDefIndex::from_tree(&tree);

        assert!(index.proves_transitively_non_replaceable_path([modelica_id]));
        assert!(index.proves_transitively_non_replaceable_path([package_id]));
    }

    #[test]
    fn short_alias_to_a_nonreplaceable_reference_is_nonreplaceable() {
        let base_id = DefId::new(91_011);
        let alias_id = DefId::new(91_012);
        let tree = index([
            ("Base".to_string(), long_class("Base", base_id)),
            (
                "Alias".to_string(),
                short_alias("Alias", alias_id, Some(base_id)),
            ),
        ]);
        let index = ClassDefIndex::from_tree(&tree);

        assert!(index.proves_transitively_non_replaceable_path([alias_id]));
    }

    #[test]
    fn short_alias_to_a_replaceable_reference_is_not_nonreplaceable() {
        let base_id = DefId::new(91_021);
        let alias_id = DefId::new(91_022);
        let mut base = long_class("Base", base_id);
        base.is_replaceable = true;
        let tree = index([
            ("Base".to_string(), base),
            (
                "Alias".to_string(),
                short_alias("Alias", alias_id, Some(base_id)),
            ),
        ]);
        let index = ClassDefIndex::from_tree(&tree);

        assert!(!index.proves_transitively_non_replaceable_path([alias_id]));
    }

    #[test]
    fn unresolved_short_alias_is_not_nonreplaceable() {
        let alias_id = DefId::new(91_031);
        let tree = index([("Alias".to_string(), short_alias("Alias", alias_id, None))]);
        let index = ClassDefIndex::from_tree(&tree);

        assert!(!index.proves_transitively_non_replaceable_path([alias_id]));
    }

    #[test]
    fn short_alias_cycle_is_not_nonreplaceable() {
        let a_id = DefId::new(91_041);
        let b_id = DefId::new(91_042);
        let tree = index([
            ("A".to_string(), short_alias("A", a_id, Some(b_id))),
            ("B".to_string(), short_alias("B", b_id, Some(a_id))),
        ]);
        let index = ClassDefIndex::from_tree(&tree);

        assert!(!index.proves_transitively_non_replaceable_path([a_id]));
        assert!(!index.proves_transitively_non_replaceable_path([b_id]));
    }

    #[test]
    fn replaceable_exposure_parent_is_not_nonreplaceable() {
        let package_id = DefId::new(91_051);
        let function_id = DefId::new(91_052);
        let function = long_class("f", function_id);
        let mut package = long_class("P", package_id);
        package.is_replaceable = true;
        package.classes.insert("f".to_string(), function);
        let tree = index([("P".to_string(), package)]);
        let index = ClassDefIndex::from_tree(&tree);

        assert!(!index.proves_transitively_non_replaceable_path([function_id]));
    }

    /// `model M  replaceable package Medium = Base; ... Medium.f(..)`: the
    /// alias segment is selected at translation when its right-hand side is
    /// transitively non-replaceable, and not when that side is replaceable.
    fn selected_alias_path(base_replaceable: bool) -> bool {
        let model_id = DefId::new(91_061);
        let alias_id = DefId::new(91_062);
        let base_id = DefId::new(91_063);
        let function_id = DefId::new(91_064);
        let mut function = long_class("f", function_id);
        function.class_type = rumoca_core::ClassType::Function;
        function.is_replaceable = true;
        let mut base = long_class("Base", base_id);
        base.is_replaceable = base_replaceable;
        base.classes.insert("f".to_string(), function);
        let mut alias = short_alias("Medium", alias_id, Some(base_id));
        alias.class_type = rumoca_core::ClassType::Package;
        alias.is_replaceable = true;
        let mut model = long_class("M", model_id);
        model.classes.insert("Medium".to_string(), alias);
        let tree = index([("M".to_string(), model), ("Base".to_string(), base)]);
        let index = ClassDefIndex::from_tree(&tree);
        assert!(!index.proves_transitively_non_replaceable_path([alias_id]));
        index.proves_selected_function_path([alias_id, function_id])
    }

    #[test]
    fn replaceable_package_alias_to_a_fixed_package_selects_its_function() {
        assert!(selected_alias_path(false));
    }

    #[test]
    fn replaceable_package_alias_to_a_replaceable_package_is_not_selected() {
        assert!(!selected_alias_path(true));
    }
}

fn external_object_descendants(
    classes: &FxHashMap<DefId, &ClassDef>,
    external_object_def_id: DefId,
) -> FxHashSet<DefId> {
    let mut derived_by_base: FxHashMap<DefId, Vec<DefId>> = FxHashMap::default();
    for (derived_def_id, class) in classes {
        for base_def_id in class.extends.iter().filter_map(|extend| extend.base_def_id) {
            derived_by_base
                .entry(base_def_id)
                .or_default()
                .push(*derived_def_id);
        }
    }

    let mut descendants = FxHashSet::default();
    let mut pending = vec![external_object_def_id];
    while let Some(base_def_id) = pending.pop() {
        let Some(derived_def_ids) = derived_by_base.get(&base_def_id) else {
            continue;
        };
        for derived_def_id in derived_def_ids {
            if descendants.insert(*derived_def_id) {
                pending.push(*derived_def_id);
            }
        }
    }
    descendants
}

/// A ClassTree that has been parsed but not yet resolved.
///
/// At this stage:
/// - Syntax is valid
/// - `def_id`, `scope_id`, `type_id` fields are all `None`
/// - The `scope_tree` only has the global scope
/// - The `type_table` only has built-in types
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ParsedTree(pub ClassTree);

impl ParsedTree {
    /// Create a new ParsedTree from a ClassTree.
    pub fn new(tree: ClassTree) -> Self {
        Self(tree)
    }

    /// Get a reference to the inner ClassTree.
    pub fn inner(&self) -> &ClassTree {
        &self.0
    }

    /// Consume and return the inner ClassTree.
    pub fn into_inner(self) -> ClassTree {
        self.0
    }
}

impl std::ops::Deref for ParsedTree {
    type Target = ClassTree;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl std::ops::DerefMut for ParsedTree {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.0
    }
}

/// A ClassTree that has completed type checking.
///
/// At this stage:
/// - All `def_id` fields are populated
/// - All `scope_id` fields are populated
/// - All `type_id` fields are populated
/// - The `type_table` contains all types
/// - Type constraints have been validated
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TypedTree(pub ClassTree);

impl TypedTree {
    /// Create a new TypedTree from a ClassTree.
    /// This should only be called by the typecheck phase.
    pub fn new(tree: ClassTree) -> Self {
        Self(tree)
    }

    /// Get a reference to the inner ClassTree.
    pub fn inner(&self) -> &ClassTree {
        &self.0
    }

    /// Consume and return the inner ClassTree.
    pub fn into_inner(self) -> ClassTree {
        self.0
    }
}

impl std::ops::Deref for TypedTree {
    type Target = ClassTree;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl std::ops::DerefMut for TypedTree {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.0
    }
}
