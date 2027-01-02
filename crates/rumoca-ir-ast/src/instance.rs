//! Instance Tree data structures for the Rumoca compiler.
//!
//! This module defines instance-related types (MLS §5.6), which represent
//! the instantiated elements with merged modifications applied.
//!
//! Uses an overlay approach where instance data is stored separately
//! and keyed by DefId, rather than bloating the core AST types with
//! optional instance fields.

#[cfg(test)]
mod tests;

use crate::AstIndexMap as IndexMap;
use indexmap::IndexSet;
use rumoca_core::{
    ComponentPath, ComponentReference as CoreComponentReference, DefId, EffectiveType, InstanceId,
    ScopeId, Span, TypeId,
};
use serde::{Deserialize, Serialize};

use crate::{
    Causality, ClassTree, ClassType, ComponentReference, Equation, Expression, StateSelect,
    Statement, Variability,
};

type FastIndexMap<K, V> = IndexMap<K, V>;

/// A fully qualified path with resolved subscripts.
///
/// Example: `"body.position[1].x"` would be represented as:
/// `[("body", []), ("position", [1]), ("x", [])]`
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct QualifiedName {
    /// Sequence of (name, subscripts) pairs.
    pub parts: Vec<(String, Vec<i64>)>,
}

/// Hashes the path's *shape* — segment count, per-segment subscripts, and
/// per-segment identifier length — never the identifier bytes.
///
/// `QualifiedName` is a live map key (`ModificationEnvironment::active`), and a
/// derived `Hash` over `Vec<(String, Vec<i64>)>` walked every identifier on
/// every probe. Hashing the shape is a strict subset of what the derived
/// `PartialEq` compares, so equal names still hash equal and the map stays
/// correct; unequal names of the same shape share a bucket and are separated by
/// the equality check. Modification environments hold one entry per modifier of
/// one instance, so those buckets stay small.
///
/// The alternative — interning each segment inside `hash` — would pay a global
/// interner probe (which hashes the identifier anyway) per map probe, i.e. more
/// work than the derive it replaces. Interning belongs at construction; that
/// means holding `VarName` segments here, which is a wider IR change than this
/// type can make on its own.
impl std::hash::Hash for QualifiedName {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.parts.len().hash(state);
        for (ident, subscripts) in &self.parts {
            ident.len().hash(state);
            subscripts.hash(state);
        }
    }
}

impl QualifiedName {
    /// Create a new empty qualified name.
    pub fn new() -> Self {
        Self { parts: Vec::new() }
    }

    /// Create a qualified name from a single identifier.
    pub fn from_ident(name: &str) -> Self {
        Self {
            parts: vec![(name.to_string(), Vec::new())],
        }
    }

    /// Create a qualified name from a structured component reference.
    pub fn from_component_reference(reference: &ComponentReference) -> Self {
        Self {
            parts: reference
                .parts
                .iter()
                .map(|part| (part.to_string(), Vec::new()))
                .collect(),
        }
    }

    /// Create a qualified name from a dot-separated string.
    ///
    /// Example: "x.start" becomes `[("x", []), ("start", [])]`
    ///
    /// Note: This does not handle array subscripts in the string format.
    /// For paths with subscripts, use the structured API instead.
    pub fn from_dotted(s: &str) -> Self {
        let parts: Vec<(String, Vec<i64>)> = rumoca_core::ComponentPath::from_flat_path(s)
            .into_parts()
            .into_iter()
            .map(|p| (p, Vec::new()))
            .collect();
        Self { parts }
    }

    /// Check if this qualified name starts with a given component name.
    ///
    /// Returns true if the first part matches the given name (ignoring subscripts).
    ///
    /// # Example
    /// ```ignore
    /// let qn = QualifiedName::from_dotted("l2.x.start");
    /// assert!(qn.starts_with("l2"));
    /// assert!(!qn.starts_with("l1"));
    /// ```
    pub fn starts_with(&self, prefix_name: &str) -> bool {
        self.parts
            .first()
            .map(|(name, _)| name == prefix_name)
            .unwrap_or(false)
    }

    /// Strip a single-component prefix from this qualified name.
    ///
    /// If the first part matches `prefix_name`, returns a new QualifiedName
    /// with the first part removed (preserving subscripts on remaining parts).
    ///
    /// Returns `None` if the name doesn't start with the prefix or has only one part.
    ///
    /// # Example
    /// ```ignore
    /// let qn = QualifiedName::from_dotted("l2.x.start");
    /// let stripped = qn.strip_prefix("l2").unwrap();
    /// assert_eq!(stripped.to_flat_string(), "x.start");
    /// ```
    pub fn strip_prefix(&self, prefix_name: &str) -> Option<Self> {
        if self.starts_with(prefix_name) && self.parts.len() > 1 {
            Some(Self {
                parts: self.parts[1..].to_vec(),
            })
        } else {
            None
        }
    }

    /// Get the first component name, if any.
    pub fn first_name(&self) -> Option<&str> {
        self.parts.first().map(|(name, _)| name.as_str())
    }

    /// Get the last component name, if any.
    pub fn last_name(&self) -> Option<&str> {
        self.parts.last().map(|(name, _)| name.as_str())
    }

    /// Return this path's parent scope.
    pub fn parent(&self) -> Option<Self> {
        if self.parts.is_empty() {
            return None;
        }
        Some(Self {
            parts: self.parts[..self.parts.len() - 1].to_vec(),
        })
    }

    /// Return true when this path contains more than one top-level segment.
    pub fn is_dotted(&self) -> bool {
        self.parts.len() > 1
    }

    /// Append a relative path to this path.
    pub fn join(&self, relative: &Self) -> Self {
        if self.is_empty() {
            return relative.clone();
        }
        if relative.is_empty() {
            return self.clone();
        }
        let mut parts = self.parts.clone();
        parts.extend(relative.parts.iter().cloned());
        Self { parts }
    }

    /// Return true when this path starts with a structured component path.
    pub fn starts_with_component_path(&self, prefix: &ComponentPath) -> bool {
        if prefix.is_root() || prefix.len() > self.parts.len() {
            return false;
        }
        self.parts
            .iter()
            .zip(prefix.parts())
            .all(|((name, subs), prefix_part)| {
                if subs.is_empty() {
                    name == prefix_part
                } else {
                    subscripted_part_matches_rendered(name, subs, prefix_part)
                }
            })
    }

    fn render_part(&self, name: &str, subs: &[i64]) -> String {
        let mut rendered = name.to_string();
        if !subs.is_empty() {
            write_subscripts(&mut rendered, subs);
        }
        rendered
    }

    /// Append a part to this qualified name.
    pub fn push(&mut self, name: String, subscripts: Vec<i64>) {
        self.parts.push((name, subscripts));
    }

    /// Create a child qualified name by appending a part.
    pub fn child(&self, name: &str) -> Self {
        let mut result = self.clone();
        result.parts.push((name.to_string(), Vec::new()));
        result
    }

    /// Check if this qualified name is empty.
    pub fn is_empty(&self) -> bool {
        self.parts.is_empty()
    }

    /// Convert to a segmented component path without flattening and reparsing.
    pub fn to_component_path(&self) -> ComponentPath {
        ComponentPath::from_parts(
            self.parts
                .iter()
                .map(|(name, subs)| self.render_part(name, subs)),
        )
    }

    /// Convert to a flat string representation (e.g., "body.position.x").
    pub fn to_flat_string(&self) -> String {
        let mut out = String::new();
        for (part_index, (name, subs)) in self.parts.iter().enumerate() {
            if part_index > 0 {
                out.push('.');
            }
            out.push_str(name);
            if subs.is_empty() {
                continue;
            }
            write_subscripts(&mut out, subs);
        }
        out
    }
}

fn write_subscripts(out: &mut String, subs: &[i64]) {
    use std::fmt::Write as _;

    out.push('[');
    for (sub_index, subscript) in subs.iter().enumerate() {
        if sub_index > 0 {
            out.push(',');
        }
        let _ = write!(out, "{subscript}");
    }
    out.push(']');
}

fn subscripted_part_matches_rendered(name: &str, subs: &[i64], rendered: &str) -> bool {
    let Some(rest) = rendered.strip_prefix(name) else {
        return false;
    };
    let Some(inner) = rest
        .strip_prefix('[')
        .and_then(|rest| rest.strip_suffix(']'))
    else {
        return false;
    };
    let mut rendered_subs = inner.split(',');
    for expected in subs {
        let Some(rendered_sub) = rendered_subs.next() else {
            return false;
        };
        if !rendered_subscript_matches(rendered_sub, *expected) {
            return false;
        }
    }
    rendered_subs.next().is_none()
}

fn rendered_subscript_matches(rendered: &str, expected: i64) -> bool {
    let (negative, digits) = if expected.is_negative() {
        let Some(digits) = rendered.strip_prefix('-') else {
            return false;
        };
        (true, digits.as_bytes())
    } else {
        if rendered.starts_with('-') {
            return false;
        }
        (false, rendered.as_bytes())
    };
    if digits.is_empty() {
        return false;
    }
    let mut magnitude = expected.unsigned_abs();
    if magnitude == 0 {
        return !negative && digits == b"0";
    }
    let mut index = digits.len();
    while magnitude > 0 {
        if index == 0 {
            return false;
        }
        index -= 1;
        if digits[index] != b'0' + (magnitude % 10) as u8 {
            return false;
        }
        magnitude /= 10;
    }
    index == 0
}

impl std::fmt::Display for QualifiedName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for (i, (name, subs)) in self.parts.iter().enumerate() {
            if i > 0 {
                write!(f, ".")?;
            }
            write!(f, "{}", name)?;
            if !subs.is_empty() {
                write!(
                    f,
                    "[{}]",
                    subs.iter()
                        .map(|s| s.to_string())
                        .collect::<Vec<_>>()
                        .join(",")
                )?;
            }
        }
        Ok(())
    }
}

/// MLS §7.2: "modification environment determines the values of modifiers"
///
/// This is built during instantiation and applied to produce instance data.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ModificationEnvironment {
    /// Active modifications by target path.
    pub active: IndexMap<QualifiedName, ModificationValue>,
}

impl ModificationEnvironment {
    /// Create a new empty modification environment.
    pub fn new() -> Self {
        Self::default()
    }

    /// Add a modification to the environment.
    ///
    /// MLS §7.2.4: Outer modifications take precedence over inner modifications.
    /// If a modification already exists for this target, the existing one is kept
    /// (it's from an outer scope).
    pub fn add(&mut self, target: QualifiedName, value: ModificationValue) {
        // Only insert if not already present (outer modifications take precedence)
        self.active.entry(target).or_insert(value);
    }

    /// Look up a modification by path.
    pub fn get(&self, target: &QualifiedName) -> Option<&ModificationValue> {
        self.active.get(target)
    }

    /// Look up an attribute modification for a component.
    ///
    /// Constructs a path like `comp_name.attr_name` and looks it up.
    /// Returns the expression value if found.
    ///
    /// # Example
    /// ```ignore
    /// // Look up x.start modification
    /// let start = mod_env.get_attr("x", "start");
    /// ```
    pub fn get_attr(&self, comp_name: &str, attr_name: &str) -> Option<&Expression> {
        let path = QualifiedName::from_ident(comp_name).child(attr_name);
        self.get(&path).map(|v| &v.value)
    }

    /// Remove all modifications that start with the given prefix name.
    ///
    /// Used when exiting a nested component scope to clean up modifications
    /// that were only relevant to that scope.
    pub fn remove_with_prefix(&mut self, prefix_name: &str) {
        self.active.retain(|k, _| !k.starts_with(prefix_name));
    }
}

/// A modification value in the modification environment.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModificationValue {
    /// The expression value of the modification.
    ///
    /// This is the resolved/evaluated form used for semantic checks during
    /// instantiation (e.g., conditional component activation).
    pub value: Expression,
    /// Optional source expression before eager resolution.
    ///
    /// When present, this preserves the symbolic modifier form (`k = parentK`)
    /// so downstream flat-output generation can keep parameter propagation
    /// relationships instead of hard-coding evaluated defaults.
    pub source: Option<Expression>,
    /// Optional lexical scope where the modifier expression was written.
    ///
    /// MLS §7.2.4: component modifications are evaluated in the scope where the
    /// modification appears, which may differ from the modified component's scope.
    pub source_scope: Option<crate::SourceScope>,
    /// The model component hierarchy level this modification was written on:
    /// 1 for a modifier in the top-level model, one more for each component
    /// level below it (MLS §8.6.2). Every constructor takes it, so a
    /// modification cannot enter the environment without one, and it is carried
    /// unchanged as the modification is shifted down to its target.
    pub level: u32,
    /// True if the modification has `each` prefix.
    pub each: bool,
    /// Number of target parts inside the innermost `each` (MLS §7.2.5).
    /// In `each c(Q(nominal = m))` this is two, in `c(each Q(nominal = v))`
    /// one, and in `c(Q(each nominal = s))` zero. This suffix stays the same
    /// as instantiation strips enclosing components from the target path.
    #[serde(default)]
    pub each_tail: usize,
    /// True if the modification has `final` prefix.
    pub final_: bool,
}

impl ModificationValue {
    /// Create a simple modification value without `each` or `final` prefixes,
    /// written on hierarchy level `level`.
    ///
    /// This is the common case for most modifications.
    pub fn simple(value: Expression, level: u32) -> Self {
        Self {
            value,
            source: None,
            source_scope: None,
            level,
            each: false,
            each_tail: 0,
            final_: false,
        }
    }

    /// Create a modification value with both `each` and `final` prefixes.
    ///
    /// MLS §7.2.5: `each` applies modification to array elements.
    /// MLS §7.2.6: `final` prevents further modification.
    pub fn with_prefixes(value: Expression, each: bool, final_: bool, level: u32) -> Self {
        Self {
            value,
            source: None,
            source_scope: None,
            level,
            each,
            each_tail: 0,
            final_,
        }
    }

    /// Create a modification value with an explicit symbolic source expression.
    pub fn with_source(value: Expression, source: Option<Expression>, level: u32) -> Self {
        Self::with_source_scope(value, source, None, level)
    }

    /// Create a modification value with source expression and lexical source scope.
    pub fn with_source_scope(
        value: Expression,
        source: Option<Expression>,
        source_scope: Option<crate::SourceScope>,
        level: u32,
    ) -> Self {
        Self::with_source_scope_and_prefixes(value, source, source_scope, false, false, level)
    }

    /// Create a modification value with source metadata and modifier prefixes.
    pub fn with_source_scope_and_prefixes(
        value: Expression,
        source: Option<Expression>,
        source_scope: Option<crate::SourceScope>,
        each: bool,
        final_: bool,
        level: u32,
    ) -> Self {
        Self {
            value,
            source,
            source_scope,
            level,
            each,
            each_tail: 0,
            final_,
        }
    }

    /// Does `each` inhibit splitting at the first component of this path?
    /// A prefix on that component itself only covers its enclosing array.
    pub fn applies_each_at(&self, path: &QualifiedName) -> bool {
        self.each && self.each_tail < path.parts.len().saturating_sub(1)
    }
}

/// A relative package name can capture constants of its enclosing package.
/// Forwarding the selection keeps the body where that name was written.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct PackageOrigin {
    pub body: crate::BodyId,
    pub member_of: DefId,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ClassOverride {
    pub alias: String,
    pub alias_def_id: DefId,
    pub target_def_id: DefId,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub target_ref: Option<ComponentReference>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub package_origin: Option<PackageOrigin>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub modifier_args: Vec<Expression>,
}

pub type ClassOverrideMap = FastIndexMap<DefId, ClassOverride>;

impl ClassOverride {
    pub fn new(
        alias: impl Into<String>,
        alias_def_id: DefId,
        target_def_id: DefId,
        target_ref: Option<ComponentReference>,
    ) -> Self {
        Self {
            alias: alias.into(),
            alias_def_id,
            target_def_id,
            target_ref,
            package_origin: None,
            modifier_args: Vec::new(),
        }
    }

    pub fn with_modifier_args(mut self, modifier_args: Vec<Expression>) -> Self {
        self.modifier_args = modifier_args;
        self
    }
}

/// How a statically resolved component type found its enclosing class.
/// A lexical member can inherit the enclosing occurrence's package selection.
/// A qualified type names its own package (MLS §5.3 and §7.3).
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum TypePackageOrigin {
    /// The class that supplied an unqualified member.
    Member(DefId),
    /// The package named by a qualified type. A relative prefix such as
    /// `Sub` in `Sub.P` can itself be a lexical member of a selected package.
    Qualified {
        package: DefId,
        member_of: Option<DefId>,
    },
}

/// Instance-specific data for a component.
///
/// This is stored in an overlay map keyed by DefId, rather than
/// being embedded in Component directly.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct InstanceData {
    /// Unique identifier for this instance.
    pub instance_id: InstanceId,
    /// Exact class occurrence that owns this component.
    pub owner_class_id: Option<InstanceId>,
    /// Structured resolved component reference for this concrete instance.
    ///
    /// This is the semantic carrier for downstream Flat/DAE phases. The
    /// rendered `qualified_name` remains useful for stable output spelling, but
    /// compiler logic should prefer this structured reference when available.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub component_ref: Option<CoreComponentReference>,
    /// Fully qualified name in the instance tree.
    pub qualified_name: QualifiedName,
    /// Source location of the component declaration that created this instance.
    pub source_location: rumoca_core::Location,
    /// Resolved array dimensions.
    pub dims: Vec<i64>,
    /// Unevaluated dimension expressions for parameter-dependent sizes.
    /// These are evaluated during flattening when parameter values are known.
    pub dims_expr: Vec<crate::Subscript>,
    /// Resolved type identity when known.
    /// Populated during instantiation/typecheck and consumed by flatten.
    pub type_id: TypeId,
    /// Declared type name from the component declaration.
    /// Used by post-instantiation type resolution to recover user-defined type IDs.
    pub type_name: String,
    /// DefId of the declared component type when available from resolve phase.
    /// Builtin types typically do not have a DefId.
    pub type_def_id: Option<DefId>,
    /// Resolved first-segment declaration of a qualified type reference.
    ///
    /// For `Medium.State`, this identifies the `Medium` class/package slot
    /// without recovering semantic structure from the rendered type name.
    pub type_reference_root_def_id: Option<DefId>,
    /// For a type resolved without a dynamic root, its lexical origin.
    #[serde(default)]
    pub type_package_origin: Option<TypePackageOrigin>,
    /// Lexical scope where this component declaration was written.
    #[serde(default)]
    pub declaration_source_scope: Option<DefId>,
    /// Active replaceable class/package redeclare overrides for this component instance.
    ///
    /// Keys are the DefIds of the redeclared local classes (e.g., `Medium`).
    /// Values retain the source alias text, effective target DefId, and the
    /// redeclare value component reference.
    /// Populated during instantiation so downstream phases can apply instance-specific
    /// package/class constants consistently (MLS §7.3).
    pub class_overrides: ClassOverrideMap,
    /// True when this component applies a self-forwarding class/package redeclare
    /// (e.g., `redeclare package Medium = Medium`) that is remapped to an active
    /// enclosing override during instantiation (MLS §7.3).
    pub has_forwarding_class_redeclare: bool,
    /// This occurrence or an enclosing occurrence retains an unapplied
    /// component redeclaration. Its dimensions cannot establish a shape proof.
    pub has_unapplied_redeclare: bool,

    // Type prefixes (MLS §4.4.2, SPEC_0022 §3.19-3.20)
    /// Variability (constant, parameter, discrete, continuous).
    pub variability: Variability,
    /// Causality (input, output, or default).
    pub causality: Causality,
    /// Flow prefix (for connectors).
    pub flow: bool,
    /// Stream prefix (for connectors).
    pub stream: bool,

    // Resolved attribute values (MLS §4.4)
    /// Start value attribute.
    pub start: Option<Expression>,
    /// Where the start attribute was written (MLS §8.6.2): the level of the
    /// modifier that set it, this component's own level for a start its
    /// declaration writes, or the type. `None` when nothing writes a start.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub start_origin: Option<rumoca_core::StartOrigin>,
    /// Fixed attribute, scalarized per component element (MLS §4.8, §4.8.6). A
    /// single value broadcasts over every element; an array carries one value
    /// per element.
    pub fixed: Option<Vec<bool>>,
    /// Minimum value attribute.
    pub min: Option<Expression>,
    /// Maximum value attribute.
    pub max: Option<Expression>,
    /// Nominal value attribute.
    pub nominal: Option<Expression>,
    /// Rank of the attribute value before broadcasting (MLS §7.2.5).
    /// Absent entries already have the component shape. An `each` value has
    /// rank zero, and an array type can supply a value of intermediate rank.
    #[serde(default, skip_serializing_if = "IndexMap::is_empty")]
    pub attribute_ranks: IndexMap<String, usize>,
    /// Quantity string attribute.
    pub quantity: Option<String>,
    /// Unit string attribute.
    pub unit: Option<String>,
    /// Display-unit string attribute.
    pub display_unit: Option<String>,
    /// Optional declaration description string (`"..."` after component declaration).
    pub description: Option<String>,
    /// State selection hint.
    pub state_select: StateSelect,

    /// Binding equation value (resolved).
    pub binding: Option<Expression>,
    /// The hierarchy level the binding was set on (MLS §8.6.2): the level of the
    /// modifier that set it, or this component's own level for a binding its
    /// declaration writes.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub binding_level: Option<u32>,
    /// Symbolic binding before evaluation for structural queries.
    ///
    /// Declarations and modifications retain their binding equation here when
    /// instantiation resolves a different value into `binding`. Flattening uses
    /// this source to preserve dependencies on changeable parent parameters.
    pub binding_source: Option<Expression>,
    /// Lexical scope where a modification-derived binding was written.
    ///
    /// Used during flattening to qualify symbolic modifier references according
    /// to MLS §7.2.4 without path-depth heuristics.
    pub binding_source_scope: Option<crate::SourceScope>,
    /// Lexical scopes where attribute modifiers were written, keyed by attribute
    /// name (`start`, `min`, `max`, `nominal`).
    pub attribute_source_scopes: IndexMap<String, crate::SourceScope>,
    /// True if binding came from a modification rather than declaration.
    pub binding_from_modification: bool,
    /// True if this is a primitive type (Real, Integer, Boolean, String).
    /// False for class types (connectors, models, records, etc.) which are
    /// containers and should not appear as flat variables.
    pub is_primitive: bool,
    /// True if the base type is Integer or Boolean (MLS §4.5).
    /// These types are discrete by default even without explicit `discrete` prefix.
    pub is_discrete_type: bool,
    /// True if this variable comes from an expandable connector (MLS §9.1.3).
    /// Unconnected expandable connector members without bindings are unused.
    pub from_expandable_connector: bool,
    /// True if this parameter has annotation(Evaluate=true) or is declared final.
    /// Structural parameters can be evaluated at compile time for if-equation
    /// branch selection (MLS §18.3).
    pub evaluate: bool,
    /// True if the declaration writes `annotation(Evaluate = false)`, which
    /// makes the parameter non-evaluable (MLS §4.5, §18.6).
    #[serde(default)]
    pub evaluate_refused: bool,
    /// True if this component declaration has the `final` prefix (MLS §7.2.6).
    /// Used for preserving flat-output declaration qualifiers.
    pub is_final: bool,
    /// True if this variable belongs to an overconstrained connector (MLS §9.4).
    /// A connector is overconstrained if its type defines an `equalityConstraint` function.
    pub is_overconstrained: bool,
    /// True if this component is declared in a protected section (MLS §4.7).
    /// Protected components are not part of the public interface and their flow
    /// variables should not count as interface flows for balance checking.
    pub is_protected: bool,
    /// True if this component's type is a `connector` class (MLS §4.7).
    /// Per MLS §4.7, only flow variables in top-level public connector components
    /// count toward the local equation size. Models/blocks (like Delta) are NOT
    /// interface connectors even if they contain sub-connectors.
    pub is_connector_type: bool,
    /// True if this component's type is an expandable connector (MLS §9.1.3).
    ///
    /// Kept on the container instance because an empty expandable connector has
    /// no flattened descendants from which later phases could recover this
    /// semantic fact.
    #[serde(default)]
    pub is_expandable_connector_type: bool,
    /// The path of the enclosing overconstrained record (MLS §9.4).
    /// E.g., "frame_a.R" for variables frame_a.R.T and frame_a.R.w.
    /// Used to group OC variables into VCG nodes for balance correction.
    pub oc_record_path: Option<String>,
    /// The output size of the enclosing record's equalityConstraint function.
    /// E.g., 3 for Orientation (returns `Real[3]`).
    pub oc_eq_constraint_size: Option<usize>,
}

impl Default for InstanceData {
    fn default() -> Self {
        Self {
            instance_id: InstanceId::default(),
            owner_class_id: None,
            component_ref: None,
            qualified_name: QualifiedName::default(),
            source_location: rumoca_core::Location::default(),
            dims: Vec::new(),
            dims_expr: Vec::new(),
            type_id: TypeId::default(),
            type_name: String::new(),
            type_def_id: None,
            type_reference_root_def_id: None,
            type_package_origin: None,
            declaration_source_scope: None,
            class_overrides: IndexMap::default(),
            has_forwarding_class_redeclare: false,
            has_unapplied_redeclare: false,
            variability: Variability::Empty,
            causality: Causality::Empty,
            flow: false,
            stream: false,
            start: None,
            start_origin: None,
            fixed: None,
            min: None,
            max: None,
            nominal: None,
            attribute_ranks: IndexMap::default(),
            quantity: None,
            unit: None,
            display_unit: None,
            description: None,
            state_select: StateSelect::default(),
            binding: None,
            binding_level: None,
            binding_source: None,
            binding_source_scope: None,
            attribute_source_scopes: IndexMap::default(),
            binding_from_modification: false,
            is_primitive: false,
            is_discrete_type: false,
            from_expandable_connector: false,
            evaluate: false,
            evaluate_refused: false,
            is_final: false,
            is_overconstrained: false,
            is_protected: false,
            is_connector_type: false,
            is_expandable_connector_type: false,
            oc_record_path: None,
            oc_eq_constraint_size: None,
        }
    }
}

/// Instance data for a class/model.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ClassInstanceData {
    /// Unique identifier for this class instance.
    pub instance_id: InstanceId,
    /// Exact structured component occurrence whose type instantiated this
    /// class. The root model has no component owner.
    pub owner_component_id: Option<InstanceId>,
    /// DefId of the class definition this instance was instantiated from.
    pub class_def_id: Option<DefId>,
    /// Fully qualified name in the instance tree.
    pub qualified_name: QualifiedName,
    /// Lexical scope of the class declaration that produced this instance.
    #[serde(default)]
    pub source_scope: Option<QualifiedName>,
    /// Resolved lexical scope of the class declaration that produced this instance.
    #[serde(default)]
    pub source_scope_id: Option<ScopeId>,
    /// Effective replaceable class/package selections in this concrete class instance.
    ///
    /// Instantiation owns this context because it is the first phase where the
    /// complete modification environment and enclosing redeclares are known.
    /// Downstream phases must consume it directly instead of reconstructing
    /// virtual class identity from instance paths.
    #[serde(default, skip_serializing_if = "IndexMap::is_empty")]
    pub class_overrides: ClassOverrideMap,
    /// Equations from this instance (not inherited).
    pub equations: Vec<InstanceEquation>,
    /// Initial equations from this instance.
    pub initial_equations: Vec<InstanceEquation>,
    /// Algorithm sections from this instance.
    pub algorithms: Vec<Vec<InstanceStatement>>,
    /// Initial algorithm sections from this instance.
    pub initial_algorithms: Vec<Vec<InstanceStatement>>,
    /// Connection statements from this instance.
    pub connections: Vec<InstanceConnection>,
    /// Resolved import map: short name → fully-qualified name (MLS §13.2).
    ///
    /// Collected from the class definition and its entire inheritance chain.
    /// Used during flattening to resolve imported short names (e.g., `pi` →
    /// `Modelica.Constants.pi`) instead of incorrectly qualifying them with
    /// the component instance prefix.
    pub resolved_imports: Vec<(String, String)>,
    /// If-equations whose branch instantiation selected by evaluating
    /// component references (SPEC_0040 DAE-C22).
    #[serde(default)]
    pub parameter_branch_selections: Vec<InstanceBranchSelection>,
}

/// An equation in the instance tree.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct InstanceEquation {
    /// The equation from the AST.
    pub equation: Equation,
    /// Origin of this equation (qualified name of the class it came from).
    pub origin: QualifiedName,
    /// Lexical source scope containing this equation.
    pub source_scope: Option<QualifiedName>,
    /// Resolved lexical source scope containing this equation.
    pub source_scope_id: Option<ScopeId>,
    /// Source span for error reporting. Never loses source location.
    pub span: Span,
}

/// An if-equation whose branch instantiation selected by evaluating
/// component references in its conditions (SPEC_0040 DAE-C22).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct InstanceBranchSelection {
    /// The conditions evaluated, up to and including the one that held.
    pub conditions: Vec<Expression>,
    /// Qualified name of the class instance the if-equation came from.
    pub origin: QualifiedName,
    /// The selected if-equation.
    pub span: Span,
}

/// A statement in the instance tree.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct InstanceStatement {
    /// The statement from the AST.
    pub statement: Statement,
    /// Origin of this statement (qualified name of the class it came from).
    pub origin: QualifiedName,
    /// Lexical source scope containing this statement.
    pub source_scope: Option<QualifiedName>,
    /// Resolved lexical source scope containing this statement.
    pub source_scope_id: Option<ScopeId>,
    /// Source span for error reporting. Never loses source location.
    pub span: Span,
}

/// A connection statement in the instance tree.
///
/// MLS §9: Connection equations.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct InstanceConnection {
    /// First connector.
    pub a: QualifiedName,
    /// Second connector.
    pub b: QualifiedName,
    /// Type of the connectors.
    pub connector_type: Option<DefId>,
    /// Source span for error reporting.
    pub span: Span,
    /// Scope where the connect statement was declared (flattened prefix).
    /// Used to determine the correct hierarchy level for flow sum equations.
    /// Empty string means root level.
    pub scope: String,
    /// Compact authoritative form for a regular vectorized connection.
    ///
    /// `a` and `b` above are the domain's first scalar member for diagnostic
    /// and compatibility views. Flattening derives all scalar members from
    /// this family at its input boundary.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub family: Option<InstanceConnectionFamily>,
}

/// A qualified connection endpoint whose subscripts are affine in a structured
/// connection family's binders.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct InstanceConnectionEndpoint {
    pub parts: Vec<(String, Vec<rumoca_core::AffineForm>)>,
}

/// Compact instance-IR representation of a regular vectorized `connect`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct InstanceConnectionFamily {
    pub domain: rumoca_core::StructuredIndexDomain,
    pub a: InstanceConnectionEndpoint,
    pub b: InstanceConnectionEndpoint,
}

/// Overlay containing instance-specific data keyed by InstanceId.
///
/// Keeps instance data separate from the core AST types to avoid
/// polluting shared definitions with per-instance state.
///
/// Note: We use InstanceId as the key because each instance gets a unique
/// InstanceId during instantiation, whereas DefIds identify declarations
/// (which can have multiple instances). InstanceId is a simple u32, so
/// lookups are O(1) with a cheap hasher for numeric keys.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct InstanceOverlay {
    /// Original subscripted endpoints removed from the equation list by
    /// Instantiate. Numeric coordinates alone do not evidence index type.
    /// Keyed by the class occurrence so the ordinary subscript checker sees
    /// the same overrides and index domains as any other expression.
    #[serde(default, skip_serializing_if = "FastIndexMap::is_empty")]
    pub connection_selections: FastIndexMap<InstanceId, Vec<ComponentReference>>,
    /// Instance data for components, keyed by their InstanceId.
    pub components: FastIndexMap<InstanceId, InstanceData>,
    /// Instance data for classes, keyed by their InstanceId.
    pub classes: FastIndexMap<InstanceId, ClassInstanceData>,
    /// True if the root model is declared with the `partial` keyword.
    /// MLS §4.7: Partial models are incomplete and shouldn't be balance-checked.
    pub is_partial: bool,
    /// Where the root class is declared (its name token), when the source has
    /// one: the span a refusal of the root class points at.
    #[serde(default)]
    pub root_class_span: Option<Span>,
    /// MLS §4.7: The class type of the root model (model, connector, record, etc.)
    pub class_type: ClassType,
    /// Optional description string from the root class declaration.
    pub root_description: Option<String>,
    /// Disabled conditional components (MLS §4.8).
    /// Contains structured instance component paths whose conditions evaluated to false.
    /// These components and their sub-components should be excluded from flattening.
    pub disabled_components: IndexSet<ComponentPath>,
    /// Component bindings introduced by an `each` modifier (MLS §7.2.5).
    ///
    /// This remains structured instantiation metadata so flattening can preserve
    /// element-wise modifier semantics when an array component stays compact.
    pub each_modifier_bindings: IndexSet<ComponentPath>,
    /// Array parent dimensions for expanded array components.
    /// When an array component like `plug_p.pin[3]` is expanded to indexed instances
    /// (`plug_p.pin[1]`, `plug_p.pin[2]`, `plug_p.pin[3]`), this map stores the parent
    /// path `plug_p.pin` with dimensions `[3]` for use in array equation expansion.
    pub array_parent_dims: IndexMap<ComponentPath, Vec<i64>>,
    /// Declarations with at least one array occurrence, including empty arrays
    /// that produce no component instances. This only vetoes universal scalar
    /// proofs; it does not identify or merge runtime occurrences.
    pub array_component_declarations: IndexSet<DefId>,
    /// Mapping from outer-prefixed paths to their corresponding inner paths (MLS §5.4).
    /// When an outer component `initialStep.stateGraphRoot` references inner `stateGraphRoot`,
    /// equations/connections using the outer prefix are redirected to the inner path.
    pub outer_prefix_to_inner: IndexMap<ComponentPath, ComponentPath>,
    /// Mapping from inner-outer component paths to their parent inner paths (MLS §5.4).
    /// When a component is declared `inner outer` (e.g., `inner outer StateGraphRoot stateGraphRoot`),
    /// it bridges two scopes: it serves as `inner` for children and as `outer` referencing the parent.
    /// Same-level connections involving the `inner outer` component should redirect to the parent's
    /// inner for flow equation scoping (e.g., `makeProduct.stateGraphRoot` → `stateGraphRoot`).
    pub inner_outer_to_parent_inner: IndexMap<ComponentPath, ComponentPath>,
    /// Names of inner declarations synthesized during instantiation retry (MLS §5.4).
    /// Populated when `outer` components had no matching `inner` and automatic
    /// synthesis succeeded.
    pub synthesized_inners: Vec<String>,
    /// Diagnostic messages attached to synthesized inner classes (MLS §5.4).
    /// Populated from each synthesized class's `missingInnerMessage` annotation
    /// when present, so the synthesized-inner warning can surface the class
    /// author's own guidance instead of a generic notice.
    pub synthesized_inner_messages: Vec<String>,
    /// Canonical type roots for compatibility checks (alias/enumeration normalization).
    /// Keys are resolved type identities and values are canonical root type identities.
    /// Populated by typecheck_instanced for flatten-time type compatibility.
    pub type_roots: IndexMap<TypeId, TypeId>,
    /// Exact nominal type identity keyed by resolved source declaration identity.
    ///
    /// This is producer-owned transition evidence from post-instantiation
    /// typechecking. Flattening uses it to type function values without
    /// interpreting their display names.
    pub type_ids_by_def_id: FastIndexMap<DefId, TypeId>,
    /// Canonical `TypeId`s proven by typechecking to denote enumerations.
    ///
    /// Effective component identities remain in `enumeration_types`; this
    /// root catalog also covers function values that do not have component
    /// occurrences in the instance overlay.
    pub enumeration_type_roots: IndexSet<TypeId>,
    /// Concrete effective types produced after instance dimensions are resolved.
    ///
    /// Each component `type_id` names exactly one descriptor in this catalog
    /// after successful post-instantiation type checking.
    pub effective_types: FastIndexMap<TypeId, EffectiveType>,
    /// Effective type identities whose exact canonical root is an enumeration.
    ///
    /// Typecheck constructs this set from its resolved `TypeTable`; later
    /// phases never infer enumeration semantics from a rendered type name.
    pub enumeration_types: IndexSet<TypeId>,
    /// MLS 3.7 §12.6: each record class's constructor inputs, in order, from
    /// the record's effective components. Instantiation issues it for every
    /// record class of the tree, so a later phase binds a constructor call by
    /// reading it rather than walking the record again.
    #[serde(default)]
    pub record_constructors: RecordConstructorTable,
    /// Number of occurrence identities allocated so far.
    ///
    /// Allocation is one-based because `InstanceId::UNSET` reserves zero, so
    /// this is also the last identity handed out.
    next_id: u32,
}

/// A scalar connect endpoint selects outside the extent instantiation proved.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExpandedConnectionIndexError {
    pub array: ComponentPath,
    pub indices: Vec<i64>,
    pub dimensions: Vec<i64>,
}

impl std::fmt::Display for ExpandedConnectionIndexError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "invalid subscripts {:?} for connection array `{}` of dimensions {:?} (MLS §10.5.1)",
            self.indices, self.array, self.dimensions
        )
    }
}

/// The array extents that instantiation/typechecking proved for concrete
/// component paths. This is a lookup boundary from an already-instantiated
/// connection endpoint to its array owner, not an identity inferred from a
/// rendered display name. An absent extent supplies no cardinality proof.
pub struct ConnectionIndexExtents<'a> {
    dimensions: rustc_hash::FxHashMap<ComponentPath, &'a [i64]>,
}

impl<'a> ConnectionIndexExtents<'a> {
    pub fn from_overlay(overlay: &'a InstanceOverlay) -> Self {
        let mut dimensions: rustc_hash::FxHashMap<_, _> = overlay
            .array_parent_dims
            .iter()
            .map(|(path, dims)| (path.clone(), dims.as_slice()))
            .collect();
        for component in overlay.components.values() {
            if !component.dims.is_empty()
                && !component.has_unapplied_redeclare
                && component.dims.iter().all(|extent| *extent >= 0)
            {
                dimensions
                    .entry(component.qualified_name.to_component_path())
                    .or_insert(&component.dims);
            }
        }
        Self { dimensions }
    }

    /// Check scalar coordinates against known declared extents. The endpoint
    /// may name a non-materialized coordinate, which is precisely why this
    /// check must precede member matching.
    pub fn validate(&self, endpoint: &QualifiedName) -> Result<(), ExpandedConnectionIndexError> {
        for (part_index, (_, indices)) in endpoint.parts.iter().enumerate() {
            if indices.is_empty() {
                continue;
            }
            let mut root = QualifiedName {
                parts: endpoint.parts[..=part_index].to_vec(),
            };
            root.parts[part_index].1.clear();
            let array = root.to_component_path();
            let Some(dims) = self.dimensions.get(&array) else {
                continue;
            };
            if indices.len() > dims.len()
                || indices
                    .iter()
                    .zip(dims.iter())
                    .any(|(index, extent)| *index < 1 || index > extent)
            {
                return Err(ExpandedConnectionIndexError {
                    array,
                    indices: indices.clone(),
                    dimensions: dims.to_vec(),
                });
            }
        }
        Ok(())
    }
}

impl InstanceOverlay {
    /// Create a new empty overlay.
    pub fn new() -> Self {
        Self::default()
    }

    /// Allocate a new unique InstanceId.
    ///
    /// Identities are one-based: `InstanceId::UNSET` is reserved so a defaulted
    /// occurrence field can never be mistaken for an allocated instance.
    pub fn alloc_id(&mut self) -> InstanceId {
        self.next_id = self
            .next_id
            .checked_add(1)
            .expect("instantiated occurrence identity space exhausted");
        InstanceId(self.next_id)
    }

    /// Number of `InstanceId`s allocated so far.
    ///
    /// Callers that snapshot a subtree use this to check that every id they
    /// allocated is still reachable through `components`/`classes`.
    pub fn allocated_instance_count(&self) -> u32 {
        self.next_id
    }

    /// Add instance data for a component.
    ///
    /// The component is keyed by its InstanceId to ensure uniqueness,
    /// since multiple instances can share the same DefId.
    pub fn add_component(&mut self, data: InstanceData) {
        let key = data.instance_id;
        self.components.insert(key, data);
    }

    /// Add instance data for a class.
    ///
    /// The class is keyed by its InstanceId to ensure uniqueness.
    pub fn add_class(&mut self, data: ClassInstanceData) {
        let key = data.instance_id;
        self.classes.insert(key, data);
    }

    /// Register a class together with the source indices of its extracted
    /// connections. Classes without selections need no secondary map entry.
    pub fn add_class_with_selections(
        &mut self,
        data: ClassInstanceData,
        selections: Vec<ComponentReference>,
    ) {
        if !selections.is_empty() {
            self.connection_selections
                .insert(data.instance_id, selections);
        }
        self.add_class(data);
    }

    /// Get instance data for a component by InstanceId.
    pub fn get_component(&self, instance_id: InstanceId) -> Option<&InstanceData> {
        self.components.get(&instance_id)
    }
}

/// A ClassTree that has completed instantiation.
///
/// At this stage:
/// - All `def_id` fields are populated
/// - All `scope_id` fields are populated
/// - All `type_id` fields are populated
/// - Instance data is available in the overlay
/// - Modifications have been merged
/// - inner/outer references are resolved
#[derive(Debug, Clone)]
pub struct InstancedTree {
    /// The underlying class tree.
    pub tree: ClassTree,
    /// Instance-specific data overlay.
    pub overlay: InstanceOverlay,
}

impl InstancedTree {
    /// Create a new InstancedTree from a ClassTree and overlay.
    pub fn new(tree: ClassTree, overlay: InstanceOverlay) -> Self {
        Self { tree, overlay }
    }

    /// Get a reference to the inner ClassTree.
    pub fn inner(&self) -> &ClassTree {
        &self.tree
    }

    /// Consume and return the inner ClassTree.
    pub fn into_inner(self) -> ClassTree {
        self.tree
    }

    /// Get the instance overlay.
    pub fn overlay(&self) -> &InstanceOverlay {
        &self.overlay
    }
}

impl std::ops::Deref for InstancedTree {
    type Target = ClassTree;
    fn deref(&self) -> &Self::Target {
        &self.tree
    }
}

impl std::ops::DerefMut for InstancedTree {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.tree
    }
}

/// The record constructor table: each record class's constructor inputs,
/// in order, by the record's declaration.
pub type RecordConstructorTable = FastIndexMap<DefId, Vec<RecordConstructorInput>>;

/// One input of a record's constructor (MLS 3.7 §12.6), in the record
/// constructor table instantiation issues.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct RecordConstructorInput {
    /// The field's name.
    pub name: String,
    /// The field does not allow a modification (`final`, by its declaration or
    /// an extends clause's modification): MLS 3.7 §12.6 makes it no input of
    /// the constructor; it keeps its binding.
    pub final_: bool,
    /// The field has a declared binding, which an omitted argument takes.
    pub has_default: bool,
}
