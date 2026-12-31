//! Shared IR primitives used by multiple Rumoca IR crates.

use indexmap::IndexSet;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::cmp::Ordering;
use std::collections::hash_map::DefaultHasher;
use std::fmt::{Display, Formatter};
use std::hash::{Hash, Hasher};
use std::sync::{Arc, OnceLock, RwLock};

use crate::{Subscript, split_path_with_indices};

mod component_refs_and_functions;
pub use component_refs_and_functions::*;

mod generated_names;
pub use generated_names::*;

mod shape_rules;
pub use shape_rules::*;

mod def_id;
pub use def_id::DefId;

mod wide_id;

mod reference_serde;
pub use reference_serde::ReferenceContractError;

mod call_results;
pub use call_results::{CallResultId, CallResultTable, CallResultWalk, WithoutCallResults};
use call_results::{ContainsExpressionChecker, StateVariableCollector, VarRefCollector};

/// Unique identity of one concrete component or class instance.
///
/// Unlike [`DefId`], this identifies a runtime occurrence rather than its
/// source declaration. The identity is allocated by instantiation and carried
/// through Flat so phase boundaries never reconstruct occurrence identity from
/// rendered names.
///
/// Instantiation allocates occurrence identities from one, so [`InstanceId::UNSET`]
/// (the `Default`) can never name a concrete occurrence. Stage contracts reject
/// it instead of accepting a defaulted identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default, Serialize, Deserialize)]
pub struct InstanceId(pub u32);

impl InstanceId {
    /// Reserved identity meaning "no allocated occurrence".
    ///
    /// Occurrence allocation is one-based, so this value is unreachable for a
    /// real instance and identifies an unset field.
    pub const UNSET: InstanceId = InstanceId(0);

    pub fn new(index: u32) -> Self {
        Self(index)
    }

    pub fn index(self) -> u32 {
        self.0
    }

    /// True when no occurrence identity has been allocated for this field.
    pub fn is_unset(self) -> bool {
        self == Self::UNSET
    }
}

impl Display for InstanceId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "InstanceId({})", self.0)
    }
}

/// Identity of one exposed function in flattened model scope.
///
/// Unlike a source [`DefId`], this distinguishes inherited or redeclared
/// function instances that originate from the same declaration.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct FunctionInstanceId(pub u32);

impl FunctionInstanceId {
    pub fn new(index: u32) -> Self {
        Self(index)
    }

    pub fn index(self) -> u32 {
        self.0
    }
}

/// Resolved function target plus the structured base-path boundary.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ResolvedFunctionReference {
    pub instance_id: FunctionInstanceId,
    pub base_part_count: usize,
    /// This exact call occurrence proved its complete MLS §6.4 exposure path
    /// transitively non-replaceable. Automatic vectorization requires this
    /// occurrence-level fact in addition to exact function-instance identity.
    pub transitively_non_replaceable: bool,
}

/// A unique identifier for a type.
///
/// TypeIds reference entries in the TypeTable and are used throughout
/// the compiler to refer to types without copying type information.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default, Serialize, Deserialize)]
pub struct TypeId(pub u32);

impl TypeId {
    /// A sentinel value representing an unknown/unresolved type.
    pub const UNKNOWN: TypeId = TypeId(u32::MAX);

    /// Create a new TypeId from an index.
    pub fn new(index: u32) -> Self {
        Self(index)
    }

    /// Get the underlying index.
    pub fn index(&self) -> u32 {
        self.0
    }

    /// Check if this is the unknown type sentinel.
    pub fn is_unknown(&self) -> bool {
        *self == Self::UNKNOWN
    }
}

impl Display for TypeId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        if self.is_unknown() {
            write!(f, "TypeId(UNKNOWN)")
        } else {
            write!(f, "TypeId({})", self.0)
        }
    }
}

/// A unique identifier for a scope in the scope tree.
///
/// ScopeIds are used for name lookup during semantic analysis (MLS §5.3).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default, Serialize, Deserialize)]
pub struct ScopeId(pub u32);

impl ScopeId {
    /// The global scope (root of scope tree).
    pub const GLOBAL: ScopeId = ScopeId(0);

    /// Create a new ScopeId from an index.
    pub fn new(index: u32) -> Self {
        Self(index)
    }

    /// Get the underlying index.
    pub fn index(&self) -> u32 {
        self.0
    }

    /// Check if this is the global scope.
    pub fn is_global(&self) -> bool {
        *self == Self::GLOBAL
    }
}

impl Display for ScopeId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        if self.is_global() {
            write!(f, "ScopeId(GLOBAL)")
        } else {
            write!(f, "ScopeId({})", self.0)
        }
    }
}

/// A source file identifier: a 64-bit hash of the file's name.
///
/// In a human-readable format (JSON) it is a decimal string, as every 64-bit
/// id is (SPEC_0007, the 64-bit id rule). In a binary format it is the newtype `SourceId` over a plain `u64`,
/// the form the Solve block digest recognizes by name and skips.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct SourceId(pub u64);

impl Serialize for SourceId {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if serializer.is_human_readable() {
            wide_id::write_text(self.0, serializer)
        } else {
            serializer.serialize_newtype_struct("SourceId", &self.0)
        }
    }
}

impl<'de> Deserialize<'de> for SourceId {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        if deserializer.is_human_readable() {
            wide_id::read_text(deserializer, "source id").map(Self)
        } else {
            u64::deserialize(deserializer).map(Self)
        }
    }
}

impl SourceId {
    /// Reserved source id for compiler-generated constructs or missing source
    /// information.
    pub const DUMMY: Self = Self(0);

    /// Build a stable source identity from a source name.
    ///
    /// Source ids are intentionally not `SourceMap` insertion indexes: AST
    /// spans are created by the parser before documents are merged, so the id
    /// must survive session/source-map reconstruction without rebasing.
    pub fn from_source_name(name: &str) -> Self {
        if name.is_empty() {
            return Self::DUMMY;
        }
        let mut hash = 0xcbf2_9ce4_8422_2325_u64;
        for byte in normalized_source_name_bytes(name) {
            hash ^= u64::from(byte);
            hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
        }
        if hash == 0 { Self(1) } else { Self(hash) }
    }
}

fn normalized_source_name_bytes(name: &str) -> impl Iterator<Item = u8> + '_ {
    name.bytes()
        .map(|byte| if byte == b'\\' { b'/' } else { byte })
}

/// A byte position in source code.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Default, Serialize, Deserialize,
)]
pub struct BytePos(pub usize);

/// Marker prefix used to encode a named function argument
/// (`f(x = expr)`) as a `FunctionCall { name: "__rumoca_named_arg__.x" }`
/// node in the flat IR.
pub const NAMED_FUNCTION_ARG_PREFIX: &str = "__rumoca_named_arg__.";

/// Marker prefix used to retain constraining-clause defaults until a
/// replaceable declaration is redeclared during instantiation.
pub const CONSTRAINEDBY_MOD_PREFIX: &str = "__constrainedby__.";

/// A span in source code (source, start, end).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct Span {
    pub source: SourceId,
    pub start: BytePos,
    pub end: BytePos,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ProvenanceSpan {
    span: Span,
}

impl ProvenanceSpan {
    pub fn new(span: Span, context: &'static str) -> Result<Self, MissingProvenanceSpan> {
        if span.is_dummy() {
            Err(MissingProvenanceSpan { context })
        } else {
            Ok(Self { span })
        }
    }

    pub fn span(self) -> Span {
        self.span
    }
}

impl From<ProvenanceSpan> for Span {
    fn from(value: ProvenanceSpan) -> Self {
        value.span
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MissingProvenanceSpan {
    context: &'static str,
}

impl MissingProvenanceSpan {
    pub fn new(context: &'static str) -> Self {
        Self { context }
    }

    pub fn context(&self) -> &'static str {
        self.context
    }
}

impl std::fmt::Display for MissingProvenanceSpan {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "missing source provenance for {}", self.context)
    }
}

impl std::error::Error for MissingProvenanceSpan {}

impl Span {
    /// A dummy span for explicitly source-free constructs.
    ///
    /// Generated source-derived IR should use the nearest owner/context span
    /// instead of this sentinel.
    pub const DUMMY: Span = Span {
        source: SourceId::DUMMY,
        start: BytePos(0),
        end: BytePos(0),
    };

    /// Create a new span.
    pub fn new(source: SourceId, start: BytePos, end: BytePos) -> Self {
        Self { source, start, end }
    }

    /// Create a span from byte offsets.
    pub fn from_offsets(source: SourceId, start: usize, end: usize) -> Self {
        Self {
            source,
            start: BytePos(start),
            end: BytePos(end),
        }
    }

    /// True when this span is the compiler-generated dummy sentinel.
    pub fn is_dummy(&self) -> bool {
        *self == Self::DUMMY
    }

    pub(crate) fn source_free_serde_default() -> Self {
        Self::DUMMY
    }

    pub fn require_provenance(
        self,
        context: &'static str,
    ) -> Result<ProvenanceSpan, MissingProvenanceSpan> {
        ProvenanceSpan::new(self, context)
    }
}

/// A parser source location.
///
/// The owning file is identified by [`SourceId`], not by an owned path string:
/// the id is computed once per file by the parser and copied into every token,
/// so cloning a `Location` is a plain memcpy with no heap traffic. Resolve the
/// human readable file name through [`crate::SourceMap`] when a diagnostic
/// needs to print it.
///
/// `Copy` is deliberately NOT derived: ~100 existing call sites clone locations
/// explicitly, and `clippy::clone_on_copy` would reject all of them at once.
#[derive(Default, Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Location {
    pub start_line: u32,
    pub start_column: u32,
    pub end_line: u32,
    pub end_column: u32,
    pub start: u32,
    pub end: u32,
    pub source: SourceId,
}

impl Location {
    /// The span covered by this location.
    ///
    /// Callers that need to reject source-free locations should gate on
    /// [`Location::has_source`] first; this method performs no validation.
    pub fn span(&self) -> Span {
        Span::from_offsets(self.source, self.start as usize, self.end as usize)
    }

    /// True when this location carries real parser provenance.
    pub fn has_source(&self) -> bool {
        self.source != SourceId::DUMMY && self.end > self.start
    }

    /// Build a location spanning from the start of `self` to the end of `end`.
    ///
    /// The source identity of `self` wins; merging locations from two different
    /// files is a caller bug and is not detected here.
    pub fn merged_with(&self, end: &Location) -> Location {
        Location {
            start_line: self.start_line,
            start_column: self.start_column,
            end_line: end.end_line,
            end_column: end.end_column,
            start: self.start,
            end: end.end,
            source: self.source,
        }
    }
}

impl Display for Location {
    /// Debug-only rendering. The source is printed as its numeric id because a
    /// `Location` cannot resolve its own file name; user-facing diagnostics must
    /// resolve the name through [`crate::SourceMap::name`].
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "source#{}:{}:{}",
            self.source.0, self.start_line, self.start_column
        )
    }
}

#[derive(Default, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Token {
    /// Token text.
    pub text: Arc<str>,
    /// Source location.
    pub location: Location,
    pub token_number: u32,
    pub token_type: u16,
}

impl std::fmt::Debug for Token {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self.text)
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum OpBinary {
    Empty,
    Add,
    Sub,
    Mul,
    Div,
    Eq,
    Neq,
    Lt,
    Le,
    Gt,
    Ge,
    And,
    Or,
    Exp,
    ExpElem,
    AddElem,
    SubElem,
    MulElem,
    DivElem,
    Assign,
}

impl OpBinary {
    pub fn is_relational(&self) -> bool {
        matches!(
            self,
            Self::Lt | Self::Le | Self::Gt | Self::Ge | Self::Eq | Self::Neq
        )
    }
}

impl Display for OpBinary {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            OpBinary::Empty => write!(f, ""),
            OpBinary::Add => write!(f, "+"),
            OpBinary::Sub => write!(f, "-"),
            OpBinary::Mul => write!(f, "*"),
            OpBinary::Div => write!(f, "/"),
            OpBinary::Eq => write!(f, "=="),
            OpBinary::Neq => write!(f, "<>"),
            OpBinary::Lt => write!(f, "<"),
            OpBinary::Le => write!(f, "<="),
            OpBinary::Gt => write!(f, ">"),
            OpBinary::Ge => write!(f, ">="),
            OpBinary::And => write!(f, "and"),
            OpBinary::Or => write!(f, "or"),
            OpBinary::Exp => write!(f, "^"),
            OpBinary::ExpElem => write!(f, ".^"),
            OpBinary::AddElem => write!(f, ".+"),
            OpBinary::SubElem => write!(f, ".-"),
            OpBinary::MulElem => write!(f, ".*"),
            OpBinary::DivElem => write!(f, "./"),
            OpBinary::Assign => write!(f, "="),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum OpUnary {
    Empty,
    Minus,
    Plus,
    DotMinus,
    DotPlus,
    Not,
}

impl Display for OpUnary {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            OpUnary::Empty => write!(f, ""),
            OpUnary::Minus => write!(f, "-"),
            OpUnary::Plus => write!(f, "+"),
            OpUnary::DotMinus => write!(f, ".-"),
            OpUnary::DotPlus => write!(f, ".+"),
            OpUnary::Not => write!(f, "not "),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Variability {
    Empty,
    Constant(Token),
    Parameter(Token),
    Discrete(Token),
    Continuous(Token),
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Causality {
    Empty,
    Input(Token),
    Output(Token),
}

/// Type of class (model, function, connector, etc.).
#[derive(Debug, Default, Clone, PartialEq, Serialize, Deserialize)]
pub enum ClassType {
    #[default]
    Model,
    Class,
    Block,
    Connector,
    Record,
    Type,
    Package,
    Function,
    Operator,
}

impl ClassType {
    /// Get the human-readable name for this class type.
    pub fn as_str(&self) -> &'static str {
        match self {
            ClassType::Model => "model",
            ClassType::Class => "class",
            ClassType::Block => "block",
            ClassType::Connector => "connector",
            ClassType::Record => "record",
            ClassType::Type => "type",
            ClassType::Package => "package",
            ClassType::Function => "function",
            ClassType::Operator => "operator",
        }
    }
}

mod var_name;
pub use var_name::{VarName, VarNameId};

/// Structured semantic reference used by Flat/DAE expressions.
///
/// `name` is a cached display/serialization spelling. `component_ref` preserves
/// the source/resolved reference structure carried forward from lowering.
/// The first and final component parts identify the resolved root occurrence
/// and exact final declaration respectively.
#[derive(Debug, Clone)]
pub struct Reference {
    name: VarName,
    component_ref: Option<ComponentReference>,
    resolved_function: Option<ResolvedFunctionReference>,
    instance_id: Option<InstanceId>,
    generated: bool,
}

impl Reference {
    pub fn new(name: impl Into<String>) -> Self {
        Self {
            name: VarName::new(name),
            component_ref: None,
            resolved_function: None,
            instance_id: None,
            generated: false,
        }
    }

    pub fn from_var_name(name: VarName) -> Self {
        Self {
            name,
            component_ref: None,
            resolved_function: None,
            instance_id: None,
            generated: false,
        }
    }

    pub fn generated(name: impl Into<String>) -> Self {
        Self {
            name: VarName::new(name),
            component_ref: None,
            resolved_function: None,
            instance_id: None,
            generated: true,
        }
    }

    pub fn generated_component_reference(component_ref: ComponentReference) -> Self {
        let name = ComponentPath::from_component_reference(&component_ref).to_flat_string();
        Self {
            name: VarName::new(name),
            component_ref: Some(component_ref),
            resolved_function: None,
            instance_id: None,
            generated: true,
        }
    }

    pub fn with_var_name(&self, name: VarName) -> Self {
        Self {
            name,
            component_ref: self.component_ref.clone(),
            resolved_function: self.resolved_function,
            instance_id: self.instance_id,
            generated: self.generated,
        }
    }

    pub fn with_rewritten_component_reference(
        &self,
        name: impl Into<String>,
        component_ref: ComponentReference,
    ) -> Self {
        Self {
            name: VarName::new(name),
            component_ref: Some(component_ref),
            resolved_function: self.resolved_function,
            instance_id: self.instance_id,
            generated: self.generated,
        }
    }

    pub fn with_component_reference(
        name: impl Into<String>,
        component_ref: ComponentReference,
    ) -> Self {
        Self {
            name: VarName::new(name),
            component_ref: Some(component_ref),
            resolved_function: None,
            instance_id: None,
            generated: false,
        }
    }

    pub fn from_component_reference(component_ref: ComponentReference) -> Self {
        let name = ComponentPath::from_component_reference(&component_ref).to_flat_string();
        Self {
            name: VarName::new(name),
            component_ref: Some(component_ref),
            resolved_function: None,
            instance_id: None,
            generated: false,
        }
    }

    pub fn as_str(&self) -> &str {
        self.name.as_str()
    }

    /// Split into `(enclosing scope, last segment)` when the name is nested.
    pub fn scope_split(&self) -> Option<(&str, &str)> {
        self.name.scope_split()
    }

    /// True when the referenced name is nested inside a component scope.
    pub fn is_nested(&self) -> bool {
        self.name.is_nested()
    }

    /// Top-level segments of the referenced name (see [`VarName::segments`]).
    pub fn segments(&self) -> Vec<&str> {
        self.name.segments()
    }

    pub fn var_name(&self) -> &VarName {
        &self.name
    }

    pub fn component_ref(&self) -> Option<&ComponentReference> {
        self.component_ref.as_ref()
    }

    pub fn resolved_function(&self) -> Option<ResolvedFunctionReference> {
        self.resolved_function
    }

    pub fn with_resolved_function(mut self, resolved: ResolvedFunctionReference) -> Self {
        self.resolved_function = Some(resolved);
        self
    }

    /// Invalidate callable-instance evidence after changing the semantic target.
    pub fn without_resolved_function(mut self) -> Self {
        self.resolved_function = None;
        self
    }

    pub fn instance_id(&self) -> Option<InstanceId> {
        self.instance_id
    }

    pub fn with_instance_id(mut self, instance_id: InstanceId) -> Self {
        self.instance_id = Some(instance_id);
        self
    }

    pub fn span(&self) -> Option<Span> {
        self.component_ref
            .as_ref()
            .and_then(|reference| (!reference.span().is_dummy()).then_some(reference.span()))
    }

    /// Element reference: this reference with a literal index appended to its
    /// last part, keeping rendered text and structure in lockstep.
    pub fn with_appended_index(&self, index: i64, span: ProvenanceSpan) -> Self {
        let rendered = format!("{}[{index}]", self.as_str());
        match self.component_ref.as_ref() {
            Some(reference) => {
                let mut parts = reference.parts().to_vec();
                parts
                    .last_mut()
                    .expect("checked component references are nonempty")
                    .subs
                    .push(Subscript::generated_index_with_provenance(index, span));
                let reference = reference
                    .with_replaced_parts(parts)
                    .expect("appending a subscript preserves every exact part identity");
                Self::with_component_reference(rendered, reference)
                    .with_optional_instance_id(self.instance_id)
                    .with_optional_resolved_function(self.resolved_function)
            }
            _ if self.generated => Self::generated(rendered)
                .with_optional_instance_id(self.instance_id)
                .with_optional_resolved_function(self.resolved_function),
            _ => Self::new(rendered)
                .with_optional_instance_id(self.instance_id)
                .with_optional_resolved_function(self.resolved_function),
        }
    }

    /// Member reference: this reference with a field part appended, keeping
    /// rendered text and structure in lockstep.
    pub fn with_appended_field(
        &self,
        field: &str,
        def_id: DefId,
        span: ProvenanceSpan,
    ) -> Result<Self, ComponentReferenceError> {
        let rendered = format!("{}.{field}", self.as_str());
        let reference = self
            .component_ref
            .as_ref()
            .ok_or(ComponentReferenceError::MissingStructuredBase)?;
        let mut parts = reference.parts().to_vec();
        parts.push(ComponentRefPart {
            ident: field.to_string(),
            span: span.span(),
            subs: Vec::new(),
            def_id,
        });
        let extended = ComponentReference::construct(reference.local(), reference.span(), parts)?;
        Ok(Self {
            name: VarName::new(rendered),
            component_ref: Some(extended),
            resolved_function: None,
            instance_id: self.instance_id,
            generated: self.generated,
        })
    }

    fn with_optional_resolved_function(
        mut self,
        resolved: Option<ResolvedFunctionReference>,
    ) -> Self {
        self.resolved_function = resolved;
        self
    }

    fn with_optional_instance_id(mut self, instance_id: Option<InstanceId>) -> Self {
        self.instance_id = instance_id;
        self
    }

    pub fn is_generated(&self) -> bool {
        self.generated
    }

    pub fn component_scope(&self) -> Option<ComponentReferenceScope<'_>> {
        self.component_ref
            .as_ref()
            .map(ComponentReference::component_scope)
    }

    pub fn parts(&self) -> &[ComponentRefPart] {
        self.component_ref
            .as_ref()
            .map(ComponentReference::parts)
            .unwrap_or(&[])
    }

    pub fn target_def_id(&self) -> Option<DefId> {
        self.component_ref
            .as_ref()
            .map(ComponentReference::target_def_id)
    }

    pub fn root_def_id(&self) -> Option<DefId> {
        self.component_ref
            .as_ref()
            .map(ComponentReference::root_def_id)
    }

    pub fn last_segment(&self) -> &str {
        self.component_ref
            .as_ref()
            .and_then(ComponentReference::last_ident)
            .unwrap_or_else(|| self.name.last_segment())
    }
}

impl PartialEq for Reference {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
            && self.component_ref == other.component_ref
            && self.resolved_function == other.resolved_function
            && self.instance_id == other.instance_id
            && self.generated == other.generated
    }
}

impl std::fmt::Display for Reference {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.name.fmt(f)
    }
}

impl From<VarName> for Reference {
    fn from(name: VarName) -> Self {
        Self::from_var_name(name)
    }
}

impl From<&str> for Reference {
    fn from(name: &str) -> Self {
        Self::new(name)
    }
}

impl From<String> for Reference {
    fn from(name: String) -> Self {
        Self::new(name)
    }
}

/// Structured view of a flattened scalar name such as `x[1,2]`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScalarNameRef<'a> {
    pub base: &'a str,
    pub indices: Vec<i64>,
}

/// Parse a flattened scalar name into its base name and integer subscripts.
pub fn parse_scalar_name(name: &str) -> Option<ScalarNameRef<'_>> {
    let (base, raw_indices) = split_trailing_subscript_suffix(name)?;
    let indices = parse_scalar_indices(raw_indices)?;
    (!indices.is_empty()).then_some(ScalarNameRef { base, indices })
}

/// Return the base name for a flattened scalar name.
pub fn strip_scalar_name_subscripts(name: &str) -> Option<&str> {
    parse_scalar_name(name).map(|scalar| scalar.base)
}

/// Return the base before a syntactic trailing subscript suffix.
///
/// This is intentionally broader than [`strip_scalar_name_subscripts`]: state
/// detection must recognize `der(x[2:n])` even though `2:n` is not a scalar
/// integer index list.
pub fn strip_trailing_subscript_suffix(name: &str) -> Option<&str> {
    if let Some(base) = strip_scalar_name_subscripts(name) {
        return Some(base);
    }
    split_trailing_subscript_suffix(name).map(|(base, _subscript)| base)
}

/// Split the final syntactic subscript suffix from a Modelica-style reference.
///
/// This recognizes a balanced trailing bracket group without requiring integer
/// scalar indices, so display/codegen boundaries can preserve text such as
/// `a[i + 1]` while still ignoring dots or brackets inside earlier segments.
pub fn split_trailing_subscript_suffix(name: &str) -> Option<(&str, &str)> {
    if !name.ends_with(']') {
        return None;
    }
    let mut depth = 0usize;
    for (idx, ch) in name.char_indices().rev() {
        match ch {
            ']' => depth += 1,
            '[' => {
                depth = depth.checked_sub(1)?;
                if depth == 0 {
                    let body = &name[idx + 1..name.len() - 1];
                    let base = &name[..idx];
                    return valid_trailing_subscript_split(base, body).then_some((base, body));
                }
            }
            _ => {}
        }
    }
    None
}

fn valid_trailing_subscript_split(base: &str, body: &str) -> bool {
    !body.trim().is_empty() && !base.is_empty() && has_balanced_subscripts(base)
}

fn parse_scalar_indices(raw_indices: &str) -> Option<Vec<i64>> {
    raw_indices
        .split(',')
        .map(str::trim)
        .map(str::parse::<i64>)
        .collect::<Result<Vec<_>, _>>()
        .ok()
}

fn has_balanced_subscripts(name: &str) -> bool {
    let mut depth = 0usize;
    for ch in name.chars() {
        match ch {
            '[' => depth += 1,
            ']' => {
                let Some(next_depth) = depth.checked_sub(1) else {
                    return false;
                };
                depth = next_depth;
            }
            _ => {}
        }
    }
    depth == 0
}

/// Modelica builtin functions (shared by flat and DAE IRs).
///
/// These are distinguished from user functions because they have
/// special semantics (e.g., `der()` identifies state variables).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum BuiltinFunction {
    // Differential operators
    /// Time derivative: der(x)
    Der,
    /// Previous value (discrete): pre(x)
    Pre,

    // Math functions
    /// Absolute value: abs(x)
    Abs,
    /// Sign function: sign(x)
    Sign,
    /// Square root: sqrt(x)
    Sqrt,
    /// Integer division: div(x, y)
    Div,
    /// Modulo: mod(x, y)
    Mod,
    /// Remainder: rem(x, y)
    Rem,
    /// Floor: floor(x)
    Floor,
    /// Ceiling: ceil(x)
    Ceil,
    /// Minimum: min(x, y)
    Min,
    /// Maximum: max(x, y)
    Max,

    // Trigonometric functions
    /// Sine: sin(x)
    Sin,
    /// Cosine: cos(x)
    Cos,
    /// Tangent: tan(x)
    Tan,
    /// Arcsine: asin(x)
    Asin,
    /// Arccosine: acos(x)
    Acos,
    /// Arctangent: atan(x)
    Atan,
    /// Two-argument arctangent: atan2(y, x)
    Atan2,

    // Hyperbolic functions
    /// Hyperbolic sine: sinh(x)
    Sinh,
    /// Hyperbolic cosine: cosh(x)
    Cosh,
    /// Hyperbolic tangent: tanh(x)
    Tanh,

    // Exponential and logarithmic
    /// Exponential: exp(x)
    Exp,
    /// Natural logarithm: log(x)
    Log,
    /// Base-10 logarithm: log10(x)
    Log10,

    // Event-related
    /// Edge detection: edge(b) - true when b changes to true
    Edge,
    /// Change detection: change(v) - true when v changes
    Change,
    /// Reinitialize state: reinit(x, expr)
    Reinit,
    /// Overloaded sample operator: sample(start, interval) event tick or
    /// sample(u[, clock]) clocked value sample.
    Sample,
    /// Clock constructor: Clock(...)
    Clock,
    /// Clocked-to-continuous value conversion: hold(u)
    Hold,
    /// Previous value on the owning clock: previous(u)
    Previous,
    /// Interval of the owning clock: interval(u)
    Interval,
    /// First tick of the owning clock: firstTick(u)
    FirstTick,
    /// Integer sub-clock conversion: subSample(u, factor)
    SubSample,
    /// Integer super-clock conversion: superSample(u, factor)
    SuperSample,
    /// Rational forward phase shift: shiftSample(u, counter[, resolution])
    ShiftSample,
    /// Rational backward phase shift: backSample(u, counter[, resolution])
    BackSample,
    /// Remove a clock association: noClock(u)
    NoClock,
    /// Initial condition: initial() - true during initialization
    Initial,
    /// Terminal condition: terminal() - true during termination
    Terminal,
    /// Suppress event generation: noEvent(expr) - pass-through
    NoEvent,
    /// Smooth operator: smooth(p, expr) - pass-through expr
    Smooth,
    /// Homotopy: homotopy(actual, simplified) - returns actual
    Homotopy,
    /// Semi-linear: semiLinear(x, k1, k2) = if x >= 0 then k1*x else k2*x
    SemiLinear,
    /// Transport delay: delay(expr, delayTime[, delayMax]).
    Delay,
    /// Integer conversion: integer(x)
    Integer,

    // Reduction operators
    /// Sum of array elements: sum(A)
    Sum,
    /// Product of array elements: product(A)
    Product,

    // Array functions
    /// Number of dimensions: ndims(A)
    Ndims,
    /// Size of dimension: size(A, i)
    Size,
    /// Scalar from single-element array: scalar(A)
    Scalar,
    /// Vector from array: vector(A)
    Vector,
    /// Matrix from array: matrix(A)
    Matrix,
    /// Identity matrix: identity(n)
    Identity,
    /// Diagonal matrix: diagonal(v)
    Diagonal,
    /// Zero array: zeros(n1, n2, ...)
    Zeros,
    /// Ones array: ones(n1, n2, ...)
    Ones,
    /// Fill array: fill(s, n1, n2, ...)
    Fill,
    /// Linearly spaced vector: linspace(x1, x2, n)
    Linspace,
    /// Transpose: transpose(A)
    Transpose,
    /// Outer product: outerProduct(v1, v2)
    OuterProduct,
    /// Symmetric matrix: symmetric(A)
    Symmetric,
    /// Cross product: cross(x, y)
    Cross,
    /// Skew symmetric matrix: skew(x)
    Skew,

    // Linear algebra
    /// Concatenate arrays: cat(dim, A, B, ...)
    Cat,
}

impl BuiltinFunction {
    /// The arguments whose values the call reads.
    ///
    /// MLS §10.1: `size(a, i)` and `ndims(a)` read only the declared
    /// dimensions of `a`, never its elements, so the array operand is not a
    /// value read; the dimension index of `size` is.
    pub fn value_args(self, args: &[Expression]) -> &[Expression] {
        match self {
            Self::Size => args.get(1..).unwrap_or_default(),
            Self::Ndims => &[],
            _ => args,
        }
    }

    /// Intrinsics whose spelling may be shadowed and therefore require their
    /// exact predefined Resolve identity.
    pub const PREDEFINED_IDENTITY_REQUIRED: &'static [Self] = &[
        Self::Sample,
        Self::Clock,
        Self::Hold,
        Self::Previous,
        Self::Interval,
        Self::FirstTick,
        Self::SubSample,
        Self::SuperSample,
        Self::ShiftSample,
        Self::BackSample,
        Self::NoClock,
        Self::Sum,
        Self::Product,
    ];

    /// Builtin variants that are represented as `Expression::BuiltinCall`.
    pub const ALL: &'static [Self] = &[
        Self::Der,
        Self::Pre,
        Self::Abs,
        Self::Sign,
        Self::Sqrt,
        Self::Div,
        Self::Mod,
        Self::Rem,
        Self::Floor,
        Self::Ceil,
        Self::Min,
        Self::Max,
        Self::Sin,
        Self::Cos,
        Self::Tan,
        Self::Asin,
        Self::Acos,
        Self::Atan,
        Self::Atan2,
        Self::Sinh,
        Self::Cosh,
        Self::Tanh,
        Self::Exp,
        Self::Log,
        Self::Log10,
        Self::Edge,
        Self::Change,
        Self::Reinit,
        Self::Sample,
        Self::Clock,
        Self::Hold,
        Self::Previous,
        Self::Interval,
        Self::FirstTick,
        Self::SubSample,
        Self::SuperSample,
        Self::ShiftSample,
        Self::BackSample,
        Self::NoClock,
        Self::Initial,
        Self::Terminal,
        Self::NoEvent,
        Self::Smooth,
        Self::Homotopy,
        Self::SemiLinear,
        Self::Delay,
        Self::Integer,
        Self::Sum,
        Self::Product,
        Self::Ndims,
        Self::Size,
        Self::Scalar,
        Self::Vector,
        Self::Matrix,
        Self::Identity,
        Self::Diagonal,
        Self::Zeros,
        Self::Ones,
        Self::Fill,
        Self::Linspace,
        Self::Transpose,
        Self::OuterProduct,
        Self::Symmetric,
        Self::Cross,
        Self::Skew,
        Self::Cat,
    ];

    /// Whether Resolve identity is required before this intrinsic can be
    /// distinguished from a same-spelling user declaration.
    pub const fn requires_predefined_identity(self) -> bool {
        matches!(
            self,
            Self::Sample
                | Self::Clock
                | Self::Hold
                | Self::Previous
                | Self::Interval
                | Self::FirstTick
                | Self::SubSample
                | Self::SuperSample
                | Self::ShiftSample
                | Self::BackSample
                | Self::NoClock
                | Self::Sum
                | Self::Product
        )
    }

    /// Try to parse a builtin spelling that needs no declaration check.
    ///
    /// Synchronous intrinsics are intentionally absent: they must be minted
    /// from their exact predefined `DefId` after Resolve.
    pub fn from_name(name: &str) -> Option<Self> {
        match name {
            // Differential
            "der" => Some(Self::Der),
            "pre" => Some(Self::Pre),
            // Math
            "abs" => Some(Self::Abs),
            "sign" => Some(Self::Sign),
            "sqrt" => Some(Self::Sqrt),
            "div" => Some(Self::Div),
            "mod" => Some(Self::Mod),
            "rem" => Some(Self::Rem),
            "floor" => Some(Self::Floor),
            "ceil" => Some(Self::Ceil),
            "min" => Some(Self::Min),
            "max" => Some(Self::Max),
            // Trig
            "sin" => Some(Self::Sin),
            "cos" => Some(Self::Cos),
            "tan" => Some(Self::Tan),
            "asin" => Some(Self::Asin),
            "acos" => Some(Self::Acos),
            "atan" => Some(Self::Atan),
            "atan2" => Some(Self::Atan2),
            // Hyperbolic
            "sinh" => Some(Self::Sinh),
            "cosh" => Some(Self::Cosh),
            "tanh" => Some(Self::Tanh),
            // Exp/Log
            "exp" => Some(Self::Exp),
            "log" => Some(Self::Log),
            "log10" => Some(Self::Log10),
            // Event
            "edge" => Some(Self::Edge),
            "change" => Some(Self::Change),
            "reinit" => Some(Self::Reinit),
            "initial" => Some(Self::Initial),
            "terminal" => Some(Self::Terminal),
            "noEvent" => Some(Self::NoEvent),
            "smooth" => Some(Self::Smooth),
            "homotopy" => Some(Self::Homotopy),
            "semiLinear" => Some(Self::SemiLinear),
            "delay" => Some(Self::Delay),
            "integer" | "Integer" => Some(Self::Integer),
            // Array
            "ndims" => Some(Self::Ndims),
            "size" => Some(Self::Size),
            "scalar" => Some(Self::Scalar),
            "vector" => Some(Self::Vector),
            "matrix" => Some(Self::Matrix),
            "identity" => Some(Self::Identity),
            "diagonal" => Some(Self::Diagonal),
            "zeros" => Some(Self::Zeros),
            "ones" => Some(Self::Ones),
            "fill" => Some(Self::Fill),
            "linspace" => Some(Self::Linspace),
            "transpose" => Some(Self::Transpose),
            "outerProduct" => Some(Self::OuterProduct),
            "symmetric" => Some(Self::Symmetric),
            "cross" => Some(Self::Cross),
            "skew" => Some(Self::Skew),
            "cat" => Some(Self::Cat),
            _ => None,
        }
    }

    /// Get the function name as a string.
    pub fn name(&self) -> &'static str {
        match self {
            Self::Der => "der",
            Self::Pre => "pre",
            Self::Abs => "abs",
            Self::Sign => "sign",
            Self::Sqrt => "sqrt",
            Self::Div => "div",
            Self::Mod => "mod",
            Self::Rem => "rem",
            Self::Floor => "floor",
            Self::Ceil => "ceil",
            Self::Min => "min",
            Self::Max => "max",
            Self::Sin => "sin",
            Self::Cos => "cos",
            Self::Tan => "tan",
            Self::Asin => "asin",
            Self::Acos => "acos",
            Self::Atan => "atan",
            Self::Atan2 => "atan2",
            Self::Sinh => "sinh",
            Self::Cosh => "cosh",
            Self::Tanh => "tanh",
            Self::Exp => "exp",
            Self::Log => "log",
            Self::Log10 => "log10",
            Self::Edge => "edge",
            Self::Change => "change",
            Self::Reinit => "reinit",
            Self::Sample => "sample",
            Self::Clock => "Clock",
            Self::Hold => "hold",
            Self::Previous => "previous",
            Self::Interval => "interval",
            Self::FirstTick => "firstTick",
            Self::SubSample => "subSample",
            Self::SuperSample => "superSample",
            Self::ShiftSample => "shiftSample",
            Self::BackSample => "backSample",
            Self::NoClock => "noClock",
            Self::Initial => "initial",
            Self::Terminal => "terminal",
            Self::NoEvent => "noEvent",
            Self::Smooth => "smooth",
            Self::Homotopy => "homotopy",
            Self::SemiLinear => "semiLinear",
            Self::Delay => "delay",
            Self::Integer => "integer",
            Self::Sum => "sum",
            Self::Product => "product",
            Self::Ndims => "ndims",
            Self::Size => "size",
            Self::Scalar => "scalar",
            Self::Vector => "vector",
            Self::Matrix => "matrix",
            Self::Identity => "identity",
            Self::Diagonal => "diagonal",
            Self::Zeros => "zeros",
            Self::Ones => "ones",
            Self::Fill => "fill",
            Self::Linspace => "linspace",
            Self::Transpose => "transpose",
            Self::OuterProduct => "outerProduct",
            Self::Symmetric => "symmetric",
            Self::Cross => "cross",
            Self::Skew => "skew",
            Self::Cat => "cat",
        }
    }
}

/// State selection hint for variables.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum StateSelect {
    /// Default behavior.
    #[default]
    Default,
    /// Never use as state.
    Never,
    /// Avoid using as state.
    Avoid,
    /// Prefer using as state.
    Prefer,
    /// Always use as state.
    Always,
}

impl StateSelect {
    /// The MLS 3.7 §4.9.7.1 preference order `never` < `avoid` < `default` <
    /// `prefer` < `always`, as a rank where a higher value is kept as a state
    /// before a lower one.
    #[must_use]
    pub const fn rank(self) -> u8 {
        match self {
            Self::Never => 0,
            Self::Avoid => 1,
            Self::Default => 2,
            Self::Prefer => 3,
            Self::Always => 4,
        }
    }
}

/// A Modelica literal value (shared by flat and DAE IRs).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Literal {
    /// Real number literal.
    Real(f64),
    /// Integer literal.
    Integer(i64),
    /// Boolean literal.
    Boolean(bool),
    /// String literal.
    String(String),
}

impl std::fmt::Display for Literal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Literal::Real(v) => write!(f, "{}", v),
            Literal::Integer(v) => write!(f, "{}", v),
            Literal::Boolean(v) => write!(f, "{}", v),
            Literal::String(v) => write!(f, "\"{}\"", crate::escape_modelica_string(v)),
        }
    }
}

/// One structured annotation attached to an external function interface.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct ExternalFunctionAnnotation {
    /// Structured annotation name segments, such as `["Library"]`.
    pub name: Vec<String>,
    /// Semantic annotation value; never a rendered source-expression string.
    pub value: Expression,
    /// Source span of the complete annotation modification.
    #[serde(
        default = "Span::source_free_serde_default",
        skip_serializing_if = "Span::is_dummy"
    )]
    pub span: Span,
}

/// External function declaration (MLS §12.9).
///
/// For functions declared with `external` to call C/Fortran code.
/// Shared by the flat and DAE IRs.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct ExternalFunction {
    /// Language specification (e.g., "C", "FORTRAN 77"). Default is "C".
    pub language: String,
    /// External function name (defaults to Modelica function name if not specified).
    pub function_name: Option<String>,
    /// Output variable that receives the return value (if any).
    pub output_name: Option<String>,
    /// Ordered argument expressions passed to the external function.
    ///
    /// MLS §12.9 permits arbitrary expressions here. Keeping the expressions
    /// in Flat/DAE form preserves ABI position, shape, declaration identity,
    /// and source provenance without recovering semantics from rendered text.
    pub args: Vec<Expression>,
    /// Structured annotations attached to the external function interface.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<ExternalFunctionAnnotation>,
}

/// What a function declaration's `Inline`/`LateInline` annotation asks for
/// (MLS §18.3).
///
/// This is the author's request, not the compiler's decision. A backend that
/// can substitute a body reads it as the highest authority it has to answer to
/// (`Never` is absolute; `Requested` asks and may still be declined for
/// legality), and a backend that cannot substitute bodies ignores it, since
/// both spellings are annotations and neither changes what the function means.
///
/// `LateInline = true` reads as `Requested` here. The two differ in *when* a
/// symbolic pipeline substitutes the body, and a compiler that substitutes at
/// one point only has one answer to give: the author asked for the call to
/// disappear.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum InlineAnnotation {
    /// The declaration wrote neither `Inline` nor `LateInline`, or wrote
    /// `LateInline = false`, which asks for nothing.
    #[default]
    Unstated,
    /// `annotation(Inline = true)` or `annotation(LateInline = true)`.
    Requested,
    /// `annotation(InlineAfterIndexReduction = true)` without an `Inline` or
    /// `LateInline` request: substitute the body only after the function has
    /// been differentiated for index reduction.
    AfterIndexReduction,
    /// `annotation(Inline = false)`. Absolute: no policy raises it.
    Never,
}

/// One original function input's role in an MLS §12.7.1 derivative call.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum FunctionDerivativeInput {
    Differentiate,
    ZeroDerivative,
    NoDerivative,
}

/// Resolved source derivative annotation, aligned with the function inputs.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct DerivativeAnnotation {
    pub derivative_function: Reference,
    pub order: u32,
    pub inputs: Vec<FunctionDerivativeInput>,
}

/// Meaning of the independent variable of a native table.
/// Time tables activate at `start` and store knots relative to `shift`.
#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub enum TableAxis {
    #[default]
    Abscissa,
    Time {
        start: f64,
        shift: f64,
    },
    /// The handle's initialization parameters are explicit operation inputs.
    TimeParameters,
}

/// Loaded external table descriptor.
///
/// Carries the evaluated numeric contents of a Modelica `ExternalObject`
/// table (e.g. `Modelica.Blocks.Tables.CombiTable1D`) across the
/// eval-DAE → solver boundary. Shared by the eval and solve crates so
/// neither side needs to depend on the other for this type alone.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ExternalTableData {
    #[serde(with = "wide_id")]
    pub id: u64,
    pub data: crate::table_runtime::TableRows,
    pub columns: Vec<usize>,
    pub smoothness: i64,
    pub extrapolation: i64,
    pub axis: TableAxis,
}

/// Source array construction, retained independently of operand shape.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum ArrayConstructor {
    /// `{a, b}`: add an outer element dimension.
    Array,
    /// `[a, b]`: promote operands and concatenate along dimension 2.
    Horizontal,
    /// `[a; b]`: promote operands and concatenate along dimension 1.
    Vertical,
}

impl ArrayConstructor {
    /// Zero-based concatenation axis; element construction has no such axis.
    pub fn concatenation_axis(self) -> Option<usize> {
        match self {
            Self::Array => None,
            Self::Horizontal => Some(1),
            Self::Vertical => Some(0),
        }
    }

    /// Construct dimensions from fully known operand dimensions. Unknown
    /// dimensions must be resolved by the caller before entering this check.
    pub fn checked_dimensions(self, operands: &[Vec<usize>]) -> Option<Vec<usize>> {
        let Some(axis) = self.concatenation_axis() else {
            let mut dimensions = vec![operands.len()];
            let Some(first) = operands.first() else {
                return Some(dimensions);
            };
            if operands.iter().any(|shape| shape != first) {
                return None;
            }
            dimensions.extend_from_slice(first);
            return Some(dimensions);
        };
        let rank = self.checked_rank(operands.iter().map(Vec::len))?;
        let mut dimensions = operands.first()?.clone();
        dimensions.resize(rank, 1);
        for operand in &operands[1..] {
            if dimensions.iter().enumerate().any(|(index, expected)| {
                index != axis && *expected != operand.get(index).copied().unwrap_or(1)
            }) {
                return None;
            }
            dimensions[axis] =
                dimensions[axis].checked_add(operand.get(axis).copied().unwrap_or(1))?;
        }
        Some(dimensions)
    }

    /// [`Self::checked_dimensions`] over signed extents, which the Flat model
    /// and constant evaluation use. A negative extent is no dimension.
    pub fn checked_signed_dimensions(self, operands: &[Vec<i64>]) -> Option<Vec<i64>> {
        let operands = operands
            .iter()
            .map(|shape| shape.iter().map(|&n| usize::try_from(n).ok()).collect())
            .collect::<Option<Vec<Vec<usize>>>>()?;
        self.checked_dimensions(&operands)?
            .into_iter()
            .map(|n| i64::try_from(n).ok())
            .collect()
    }
}

/// Semantic expression tree shared by Flat and DAE IR.
///
/// AST keeps a separate syntax-preserving expression type with tokens,
/// parentheses, named arguments, and class-modification syntax. This type is the
/// post-AST semantic expression grammar used once names have been lowered to
/// structured `Reference`s and builtin calls have been identified.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Expression {
    Binary {
        op: OpBinary,
        lhs: Box<Expression>,
        rhs: Box<Expression>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    Unary {
        op: OpUnary,
        rhs: Box<Expression>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    VarRef {
        name: Reference,
        subscripts: Vec<Subscript>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    BuiltinCall {
        function: BuiltinFunction,
        args: Vec<Expression>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    FunctionCall {
        name: Reference,
        args: Vec<Expression>,
        #[serde(default)]
        is_constructor: bool,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    /// One semantically resolved invocation of the predefined `String`
    /// conversion operator (MLS §3.7.1).
    ///
    /// Keeping this distinct from a user function or type constructor makes
    /// the accepted overload explicit and retains the resolved predefined
    /// declaration identity without marker calls or argument-name strings.
    StringConversion {
        declaration: DefId,
        value: Box<Expression>,
        format: StringConversionFormat,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    Literal {
        value: Literal,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    If {
        branches: Vec<(Expression, Expression)>,
        else_branch: Box<Expression>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    Array {
        elements: Vec<Expression>,
        kind: ArrayConstructor,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    Tuple {
        elements: Vec<Expression>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    Range {
        start: Box<Expression>,
        step: Option<Box<Expression>>,
        end: Box<Expression>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    ArrayComprehension {
        expr: Box<Expression>,
        indices: Vec<ComprehensionIndex>,
        filter: Option<Box<Expression>>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    Index {
        base: Box<Expression>,
        subscripts: Vec<Subscript>,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    FieldAccess {
        base: Box<Expression>,
        field: String,
        field_def_id: DefId,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    Empty {
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
    /// The whole result of one shared record-returning call, kept once by the
    /// owning model (MLS §7.2.3). A field binding reads it as
    /// `FieldAccess { base: CallResult { .. }, .. }`.
    CallResult {
        id: CallResultId,
        #[serde(
            default = "Span::source_free_serde_default",
            skip_serializing_if = "Span::is_dummy"
        )]
        span: Span,
    },
}

/// Return the concrete component path denoted by a Flat/DAE expression.
///
/// Projected record fields and expanded component-array elements are represented
/// structurally as `FieldAccess` and `Index` nodes. Evaluators must retain those
/// indices when looking up a parameter such as `records[1,2].n`; rendering only
/// the base field silently falls back to declaration defaults.
pub fn flat_expression_component_path(expr: &Expression) -> Option<ComponentPath> {
    match expr {
        Expression::VarRef {
            name, subscripts, ..
        } => append_concrete_subscripts(ComponentPath::from_flat_path(name.as_str()), subscripts),
        Expression::Index {
            base, subscripts, ..
        } => append_concrete_subscripts(flat_expression_component_path(base)?, subscripts),
        Expression::FieldAccess { base, field, .. } => Some(
            flat_expression_component_path(base)?.join(&ComponentPath::from_parts([field.clone()])),
        ),
        _ => None,
    }
}

fn append_concrete_subscripts(
    path: ComponentPath,
    subscripts: &[Subscript],
) -> Option<ComponentPath> {
    if subscripts.is_empty() {
        return Some(path);
    }
    let mut parts = path.into_parts();
    let last = parts.last_mut()?;
    let mut values = Vec::with_capacity(subscripts.len());
    for subscript in subscripts {
        let value = match subscript {
            Subscript::Index { value, .. } => *value,
            Subscript::Expr { expr, .. } => match expr.as_ref() {
                Expression::Literal {
                    value: Literal::Integer(value),
                    ..
                } => *value,
                _ => return None,
            },
            Subscript::Colon { .. } => return None,
        };
        values.push(value.to_string());
    }
    last.push('[');
    last.push_str(&values.join(","));
    last.push(']');
    Some(ComponentPath::from_parts(parts))
}

impl Expression {
    pub fn with_span(self, span: Span) -> Self {
        if span.is_dummy() {
            self
        } else {
            self.map_span(|_| span)
        }
    }

    pub fn span(&self) -> Option<Span> {
        let span = match self {
            Expression::VarRef { name, span, .. } => {
                return (!span.is_dummy()).then_some(*span).or_else(|| name.span());
            }
            Expression::Binary { span, .. }
            | Expression::Unary { span, .. }
            | Expression::BuiltinCall { span, .. }
            | Expression::FunctionCall { span, .. }
            | Expression::StringConversion { span, .. }
            | Expression::Literal { span, .. }
            | Expression::If { span, .. }
            | Expression::Array { span, .. }
            | Expression::Tuple { span, .. }
            | Expression::Range { span, .. }
            | Expression::ArrayComprehension { span, .. }
            | Expression::Index { span, .. }
            | Expression::FieldAccess { span, .. }
            | Expression::CallResult { span, .. }
            | Expression::Empty { span } => *span,
        };
        (!span.is_dummy()).then_some(span)
    }

    pub fn require_span(
        &self,
        context: &'static str,
    ) -> Result<ProvenanceSpan, MissingProvenanceSpan> {
        self.span()
            .map(|span| span.require_provenance(context))
            .unwrap_or_else(|| Err(MissingProvenanceSpan::new(context)))
    }

    fn map_span(mut self, f: impl FnOnce(Span) -> Span) -> Self {
        let span_slot = match &mut self {
            Expression::Binary { span, .. }
            | Expression::Unary { span, .. }
            | Expression::VarRef { span, .. }
            | Expression::BuiltinCall { span, .. }
            | Expression::FunctionCall { span, .. }
            | Expression::StringConversion { span, .. }
            | Expression::Literal { span, .. }
            | Expression::If { span, .. }
            | Expression::Array { span, .. }
            | Expression::Tuple { span, .. }
            | Expression::Range { span, .. }
            | Expression::ArrayComprehension { span, .. }
            | Expression::Index { span, .. }
            | Expression::FieldAccess { span, .. }
            | Expression::CallResult { span, .. }
            | Expression::Empty { span } => span,
        };
        *span_slot = f(*span_slot);
        self
    }

    /// Whether `predicate` holds for this expression or any part of it,
    /// following each [`Expression::CallResult`] into its entry in `calls`.
    pub fn contains_subexpression(
        &self,
        calls: &dyn CallResultTable,
        mut predicate: impl FnMut(&Expression) -> bool,
    ) -> bool {
        let mut checker = ContainsExpressionChecker {
            found: false,
            predicate: &mut predicate,
            calls: CallResultWalk::new(calls),
        };
        crate::ExpressionVisitor::visit_expression(&mut checker, self);
        checker.found
    }

    /// Collect `der(x)` states, following call results into `calls`.
    pub fn collect_state_variables(
        &self,
        calls: &dyn CallResultTable,
        states: &mut impl Extend<VarName>,
    ) {
        let mut out = IndexSet::new();
        let mut collector = StateVariableCollector {
            states: &mut out,
            calls: CallResultWalk::new(calls),
        };
        crate::ExpressionVisitor::visit_expression(&mut collector, self);
        states.extend(out);
    }

    /// Collect every variable the expression reads, including those read by
    /// the arguments of a shared call it reaches through `calls`.
    pub fn collect_var_refs(&self, calls: &dyn CallResultTable, vars: &mut impl Extend<VarName>) {
        let mut out = IndexSet::new();
        let mut collector = VarRefCollector {
            vars: &mut out,
            calls: CallResultWalk::new(calls),
        };
        crate::ExpressionVisitor::visit_expression(&mut collector, self);
        vars.extend(out);
    }

    /// Structural expression equality for semantic IR consumers.
    ///
    /// Source spans are intentionally ignored: they identify where a semantic
    /// expression came from, not the expression's mathematical identity.
    pub fn semantically_eq_ignoring_spans(&self, rhs: &Expression) -> bool {
        expressions_semantically_equal(self, rhs)
    }
}

/// The two mutually exclusive formatting overload families of predefined
/// `String(...)`.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum StringConversionFormat {
    Options {
        minimum_length: Option<Box<Expression>>,
        left_justified: Option<Box<Expression>>,
        significant_digits: Option<Box<Expression>>,
    },
    Format {
        value: Box<Expression>,
    },
}

impl StringConversionFormat {
    pub fn operands(&self) -> impl Iterator<Item = &Expression> {
        let operands = match self {
            Self::Options {
                minimum_length,
                left_justified,
                significant_digits,
            } => [
                minimum_length.as_deref(),
                left_justified.as_deref(),
                significant_digits.as_deref(),
            ],
            Self::Format { value } => [Some(value.as_ref()), None, None],
        };
        operands.into_iter().flatten()
    }
}

mod expression_semantics;
pub use expression_semantics::{expression_semantic_fingerprint, expressions_semantically_equal};

#[cfg(test)]
mod tests;
