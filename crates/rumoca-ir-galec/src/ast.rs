//! Array-native GALEC AST (eFMI 1.0.0 Beta 2, §3.2) per SPEC_0034 GAL-026.
//!
//! The AST covers the full fixed-sample discrete subset of GALEC plus the
//! error-signal machinery (GAL-018). Shapes that the grammar makes illegal are
//! made unrepresentable where cheap:
//!
//! - the six block-interface methods are dedicated [`Block`] fields, so a
//!   block always has exactly the six interface functions and
//!   [`BlockMethod`] has no parameter list (trap T1);
//! - unary minus takes a [`Reference`], not an expression (trap T4); use
//!   [`Expression::negated_real`] / [`Expression::negated_integer`] to negate
//!   arbitrary expressions;
//! - if-expressions have a mandatory `else` branch (trap T12);
//! - block-interface methods expose only [`PredefinedSignal`]s (§3.10 §1.3).
//!
//! Everything else (name legality, typing, escape-set dataflow, dimensional
//! analysis) is the future validator's job and is deliberately *not* encoded
//! structurally.
//!
//! # Source spans (SPEC_0034 D11 / GAL-014)
//!
//! Nodes carry a `rumoca_core::Span` so diagnostics, the `.alg` LSP, and
//! codegen provenance can point at where a construct came from — uniform with
//! the rest of Rumoca. Parsed nodes span the `.alg` text; codegen-generated
//! nodes carry the originating Modelica span, or [`Span::DUMMY`] when there is
//! no source.
//!
//! Spans currently live on declarations, block/method/compartment/function
//! nodes, [`Spanned`] statements, [`Name`]s, and [`RefPart`]s. Interior
//! **expression** operands (binary/if/literal subnodes) carry no span of their
//! own yet: they locate via their enclosing statement / reference / name span,
//! which is why the parser reconstructs a statement span from its target
//! reference and a diagnostic on a bare expression falls back to that coarser
//! anchor. Per-expression spans (`Spanned<Expression>`) are tracked follow-up
//! work; nothing here claims unconditional per-node coverage.
//!
//! Spans are **provenance, not identity**: they participate in derived
//! `PartialEq` (matching the Modelica AST), so structural comparisons such as
//! round-trip AST equality normalize spans to `DUMMY` first.

// The GALEC AST's span type IS the foundation `rumoca_core::Span` (D11). It is
// imported privately, not re-exported: SPEC_0029 §8 forbids exposing another
// crate's symbols via `pub use`, so downstream crates import `rumoca_core::Span`
// directly rather than through `rumoca_ir_galec::ast::Span`.
use rumoca_core::Span;
use serde::Serialize;

/// A node paired with its source [`Span`] — the span carrier for enums (whose
/// variants cannot each hold a field ergonomically) and for statement lists.
/// Structs instead carry an inline `span` field.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Spanned<T> {
    pub node: T,
    pub span: Span,
}

impl<T> Spanned<T> {
    /// Pair a node with a real source span.
    pub fn new(node: T, span: Span) -> Self {
        Self { node, span }
    }

    /// Pair a node with [`Span::DUMMY`] (codegen-generated / test construction
    /// with no `.alg` source).
    pub fn dummy(node: T) -> Self {
        Self {
            node,
            span: Span::DUMMY,
        }
    }
}

/// A plain GALEC identifier (ASCII-letter-first; legality checked by the
/// validator, trap T13).
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Identifier(pub String);

impl Identifier {
    /// Create an identifier from any string-like value.
    pub fn new(name: impl Into<String>) -> Self {
        Self(name.into())
    }

    /// The identifier text.
    #[must_use]
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

/// A GALEC name: a plain identifier or a quoted identifier such as
/// `'a.b[2].c'` or `'previous(x)'` (traceability device, trap T13).
///
/// The quoted variant stores the content *between* the quotes; target templates
/// add the surrounding `'` characters. Whole-block construction checks the
/// quoted content (scalarized-reference structure and no whitespace).
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Name {
    /// Plain identifier, e.g. `firstTick`, with its source span (D11).
    Ident(Identifier, Span),
    /// Quoted identifier content, e.g. `previous(feedback.y)` for
    /// `'previous(feedback.y)'`, with its source span (D11).
    Quoted(String, Span),
}

impl Name {
    /// Plain identifier name (source-free; span [`Span::DUMMY`]).
    pub fn ident(name: impl Into<String>) -> Self {
        Self::Ident(Identifier::new(name), Span::DUMMY)
    }

    /// Quoted identifier name (content without the surrounding quotes;
    /// source-free, span [`Span::DUMMY`]).
    pub fn quoted(content: impl Into<String>) -> Self {
        Self::Quoted(content.into(), Span::DUMMY)
    }

    /// The name's source span (D11).
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Self::Ident(_, span) | Self::Quoted(_, span) => *span,
        }
    }

    /// The name's lexeme (identifier text or quoted content), independent of
    /// span. This is the name's *identity* for "same name" comparisons that
    /// must not depend on provenance — the derived [`PartialEq`] on `Name`
    /// includes the span, so a span-sensitive comparison of two spellings of
    /// the same name would wrongly differ (D11: spans are provenance, not
    /// identity).
    #[must_use]
    pub fn lexeme(&self) -> &str {
        match self {
            Self::Ident(identifier, _) => identifier.as_str(),
            Self::Quoted(content, _) => content.as_str(),
        }
    }
}

/// GALEC primitive types (§3.1: there is no String type).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum ScalarType {
    Real,
    Integer,
    Boolean,
}

impl ScalarType {
    /// GALEC keyword for the type.
    #[must_use]
    pub const fn keyword(self) -> &'static str {
        match self {
            Self::Real => "Real",
            Self::Integer => "Integer",
            Self::Boolean => "Boolean",
        }
    }
}

/// Declared type of a variable: a primitive or a state-compartment (record)
/// reference (S-2.7).
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum TypeRef {
    Primitive(ScalarType),
    /// Component type: the name of a `record` state compartment.
    Compartment(Name),
}

/// One declared dimension of a multi-dimensional variable.
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Dimension {
    /// Derived dimension `:` — legal only for function *input* parameters
    /// (S-2.14); enforced by the validator.
    Derived,
    /// A constant-scalar-integer-expression (literal at block level, S-2.13).
    Expr(Expression),
}

/// Modelica-style `(min = …, max = …)` declaration attributes (Beta 2 grammar
/// gap adopted per SPEC_0034 D7; semantics: saturation ranges, trap T3).
#[derive(Debug, Clone, PartialEq, Default, Serialize)]
pub struct RangeAttributes {
    pub min: Option<Expression>,
    pub max: Option<Expression>,
}

impl RangeAttributes {
    /// True when neither bound is present (nothing to print).
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.min.is_none() && self.max.is_none()
    }
}

/// A variable declaration: type, name, dimensions, range attributes.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct VariableDeclaration {
    pub ty: TypeRef,
    pub name: Name,
    /// Empty means scalar (zero-dimensional, S-2.12).
    pub dimensions: Vec<Dimension>,
    pub range: RangeAttributes,
    /// Source span of the declaration (D11).
    pub span: Span,
}

impl VariableDeclaration {
    /// Scalar declaration of a primitive type without range attributes.
    pub fn scalar(ty: ScalarType, name: Name) -> Self {
        Self {
            ty: TypeRef::Primitive(ty),
            name,
            dimensions: Vec::new(),
            range: RangeAttributes::default(),
            span: Span::DUMMY,
        }
    }
}

/// Causality of a block-interface variable declared before `protected` (D7).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum InterfaceKind {
    /// `input Real u;` — writable only in InitializeInputs.
    Input,
    /// `output Real y;` — control-output.
    Output,
    /// `parameter Real p;` before `protected` — tunable parameter.
    TunableParameter,
}

/// Kind of a block-internal state entity declared after `protected`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum ProtectedKind {
    /// `parameter` after `protected` — dependent parameter, recomputed in
    /// `InitializeDependentParameters`.
    DependentParameter,
    /// `constant` — value never changes after initialization.
    Constant,
    /// Plain declaration — discrete state (e.g. `'previous(x)'`, trap T2).
    State,
}

/// A block-interface variable (before `protected`).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct InterfaceVariable {
    pub kind: InterfaceKind,
    pub decl: VariableDeclaration,
    /// Manifest-bound start value mirroring the initialization assignment
    /// (GAL-020). Row-major for arrays. Not part of `.alg` concrete syntax
    /// and not read by this crate's validator; the start-mirrors-initialization
    /// cross-check (GAL-017/GAL-020) is owned by the projection and
    /// manifest layers (`rumoca-phase-codegen::galec`).
    pub start: Option<Expression>,
}

/// A block-internal state entity (after `protected`).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct ProtectedEntity {
    pub kind: ProtectedKind,
    pub decl: VariableDeclaration,
    /// Manifest-bound start value; see [`InterfaceVariable::start`].
    pub start: Option<Expression>,
}

/// A `record … end …;` state compartment declaration (S-2.2). Entities
/// reuse [`ProtectedEntity`] because the grammar allows the same
/// `constant`/`parameter` prefixes on compartment entities as on block-level
/// state entities, and manifest generation needs `start` for every state
/// variable including compartment members (GAL-020).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct StateCompartment {
    pub name: Name,
    pub entities: Vec<ProtectedEntity>,
    /// Source span of the `record … end …;` declaration (D11).
    pub span: Span,
}

/// The six predefined error signals with their normative 32-bit encoding
/// positions (§3.10 §1.6). Block-interface methods may expose only these.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum PredefinedSignal {
    InvalidArgument,
    Overflow,
    Nan,
    SolveLinearEquationsFailed,
    NoSolutionFound,
    UnspecifiedError,
}

impl PredefinedSignal {
    /// All six predefined signals in bit order.
    pub const ALL: [Self; 6] = [
        Self::InvalidArgument,
        Self::Overflow,
        Self::Nan,
        Self::SolveLinearEquationsFailed,
        Self::NoSolutionFound,
        Self::UnspecifiedError,
    ];

    /// GALEC signal name.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Self::InvalidArgument => "INVALID_ARGUMENT",
            Self::Overflow => "OVERFLOW",
            Self::Nan => "NAN",
            Self::SolveLinearEquationsFailed => "SOLVE_LINEAR_EQUATIONS_FAILED",
            Self::NoSolutionFound => "NO_SOLUTION_FOUND",
            Self::UnspecifiedError => "UNSPECIFIED_ERROR",
        }
    }

    /// Bit position in the 32-bit `ErrorSignalStatus` value (bits 0–5;
    /// bits 6–15 are reserved and must stay zero).
    #[must_use]
    pub const fn bit(self) -> u8 {
        match self {
            Self::InvalidArgument => 0,
            Self::Overflow => 1,
            Self::Nan => 2,
            Self::SolveLinearEquationsFailed => 3,
            Self::NoSolutionFound => 4,
            Self::UnspecifiedError => 5,
        }
    }
}

/// The six mandatory block-interface method kinds (§3.4).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum BlockMethodKind {
    InitializeConstants,
    InitializeTunableParameters,
    InitializeDependentParameters,
    InitializeInputs,
    InitializeStatesAndOutputs,
    DoStep,
}

impl BlockMethodKind {
    /// Whether a value from this initializer is already defined on entry.
    #[must_use]
    pub fn initialized_on_entry(self, initializer: Self) -> bool {
        Self::ALL
            .into_iter()
            .take_while(|kind| *kind != self)
            .any(|kind| kind == initializer)
    }

    /// The default initialization sequence, followed by sampling.
    pub const ALL: [Self; 6] = [
        Self::InitializeConstants,
        Self::InitializeTunableParameters,
        Self::InitializeDependentParameters,
        Self::InitializeInputs,
        Self::InitializeStatesAndOutputs,
        Self::DoStep,
    ];
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Self::InitializeConstants => "InitializeConstants",
            Self::InitializeTunableParameters => "InitializeTunableParameters",
            Self::InitializeDependentParameters => "InitializeDependentParameters",
            Self::InitializeInputs => "InitializeInputs",
            Self::InitializeStatesAndOutputs => "InitializeStatesAndOutputs",
            Self::DoStep => "DoStep",
        }
    }
}

/// A block-interface method body. Parameter-free by construction (trap T1);
/// its name is fixed by its position in [`Block`]. Exposable signals are
/// restricted to the six predefined ones by construction (§3.10 §1.3).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct BlockMethod {
    /// `signals …;` clause; must equal the computed escape set (validator).
    pub signals: Vec<PredefinedSignal>,
    /// Method-local `protected` variables (not listed in the manifest).
    pub locals: Vec<VariableDeclaration>,
    pub statements: Vec<Spanned<Statement>>,
    /// Source span of the method body (D11); `DUMMY` for the empty default.
    pub span: Span,
}

impl Default for BlockMethod {
    fn default() -> Self {
        Self {
            signals: Vec::new(),
            locals: Vec::new(),
            statements: Vec::new(),
            span: Span::DUMMY,
        }
    }
}

/// `function` (stateless) vs `method` (stateful), S-2.3.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum FunctionKind {
    /// `function` — must not write state nor call stateful functions.
    Stateless,
    /// `method` — may write state variables.
    Stateful,
}

impl FunctionKind {
    /// GALEC keyword for the function kind.
    #[must_use]
    pub const fn keyword(self) -> &'static str {
        match self {
            Self::Stateless => "function",
            Self::Stateful => "method",
        }
    }
}

/// `input` / `output` data-flow direction of a function parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Direction {
    Input,
    Output,
}

impl Direction {
    /// GALEC keyword for the direction.
    #[must_use]
    pub const fn keyword(self) -> &'static str {
        match self {
            Self::Input => "input",
            Self::Output => "output",
        }
    }
}

/// A function parameter declaration.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Parameter {
    pub direction: Direction,
    pub decl: VariableDeclaration,
}

/// A user-defined function (everything except the six block functions).
/// Must be transitively called from `DoStep` (S-2.11; validator).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct UserFunction {
    pub kind: FunctionKind,
    pub name: Name,
    /// `signals …;` clause; may include user-defined signals.
    pub signals: Vec<Identifier>,
    pub parameters: Vec<Parameter>,
    pub locals: Vec<VariableDeclaration>,
    pub statements: Vec<Spanned<Statement>>,
    /// Source span of the function declaration (D11).
    pub span: Span,
}

/// A GALEC `block` — the grammar's only start symbol (R-2.1).
///
/// Section order follows G-2.1: interface variables, `protected`,
/// compartments, protected entities, error signals, protected functions,
/// `public`, the six interface functions and no other public functions.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Block {
    pub name: Name,
    /// Interface variables before `protected` (inputs, then outputs, then
    /// tunable parameters; ordering checked by the validator).
    pub interface: Vec<InterfaceVariable>,
    /// `record` state compartments (protected section).
    pub compartments: Vec<StateCompartment>,
    /// Protected state entities: dependent parameters, constants, states.
    pub protected: Vec<ProtectedEntity>,
    /// User error-signal declarations `signal Name;` (≤ 16; validator).
    pub error_signals: Vec<Identifier>,
    /// Functions declared in the protected section.
    pub protected_functions: Vec<UserFunction>,
    pub initialize_constants: BlockMethod,
    pub initialize_tunable_parameters: BlockMethod,
    pub initialize_dependent_parameters: BlockMethod,
    pub initialize_inputs: BlockMethod,
    pub initialize_states_and_outputs: BlockMethod,
    pub do_step: BlockMethod,
    /// Additional public functions after the six methods.
    pub public_functions: Vec<UserFunction>,
    /// Source span of the whole `block … end …;` (D11).
    pub span: Span,
}

impl Block {
    #[must_use]
    pub const fn method(&self, kind: BlockMethodKind) -> &BlockMethod {
        match kind {
            BlockMethodKind::InitializeConstants => &self.initialize_constants,
            BlockMethodKind::InitializeTunableParameters => &self.initialize_tunable_parameters,
            BlockMethodKind::InitializeDependentParameters => &self.initialize_dependent_parameters,
            BlockMethodKind::InitializeInputs => &self.initialize_inputs,
            BlockMethodKind::InitializeStatesAndOutputs => &self.initialize_states_and_outputs,
            BlockMethodKind::DoStep => &self.do_step,
        }
    }

    pub const fn method_mut(&mut self, kind: BlockMethodKind) -> &mut BlockMethod {
        match kind {
            BlockMethodKind::InitializeConstants => &mut self.initialize_constants,
            BlockMethodKind::InitializeTunableParameters => &mut self.initialize_tunable_parameters,
            BlockMethodKind::InitializeDependentParameters => {
                &mut self.initialize_dependent_parameters
            }
            BlockMethodKind::InitializeInputs => &mut self.initialize_inputs,
            BlockMethodKind::InitializeStatesAndOutputs => &mut self.initialize_states_and_outputs,
            BlockMethodKind::DoStep => &mut self.do_step,
        }
    }

    /// Materialize projected starts in their causality-specific initializers.
    /// The projection replaces dependent starts with their live binding program.
    pub fn initialize_from_starts(&mut self) {
        use BlockMethodKind as K;
        let public = self.interface.iter().map(|var| {
            let kind = match var.kind {
                InterfaceKind::Input => K::InitializeInputs,
                InterfaceKind::TunableParameter => K::InitializeTunableParameters,
                InterfaceKind::Output => K::InitializeStatesAndOutputs,
            };
            (kind, &var.decl, var.start.as_ref())
        });
        let protected = self.protected.iter().map(|var| {
            let kind = match var.kind {
                ProtectedKind::Constant => K::InitializeConstants,
                ProtectedKind::DependentParameter => K::InitializeDependentParameters,
                ProtectedKind::State => K::InitializeStatesAndOutputs,
            };
            (kind, &var.decl, var.start.as_ref())
        });
        let assignments = public
            .chain(protected)
            .filter_map(|(kind, decl, start)| {
                let value = start?.clone();
                let target = Reference::State(vec![RefPart {
                    name: decl.name.clone(),
                    subscripts: Vec::new(),
                    span: decl.span,
                }]);
                Some((
                    kind,
                    Spanned::new(Statement::Assignment { target, value }, decl.span),
                ))
            })
            .collect::<Vec<_>>();
        for (kind, statement) in assignments {
            self.method_mut(kind).statements.push(statement);
        }
    }

    /// A block with the given name, empty sections, and the six mandatory
    /// (initially empty) block-interface methods.
    pub fn new(name: Name) -> Self {
        Self {
            name,
            interface: Vec::new(),
            compartments: Vec::new(),
            protected: Vec::new(),
            error_signals: Vec::new(),
            protected_functions: Vec::new(),
            initialize_constants: BlockMethod::default(),
            initialize_tunable_parameters: BlockMethod::default(),
            initialize_dependent_parameters: BlockMethod::default(),
            initialize_inputs: BlockMethod::default(),
            initialize_states_and_outputs: BlockMethod::default(),
            do_step: BlockMethod::default(),
            public_functions: Vec::new(),
            span: Span::DUMMY,
        }
    }
}

/// One dotted part of a reference: name plus optional subscripts.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct RefPart {
    pub name: Name,
    /// `computed-dimensions`: constant-scalar-integer-expressions (S-3.1).
    pub subscripts: Vec<Expression>,
    /// Source span of the part's `name` (D11). Subscripts are unspanned
    /// expressions in M1, so this covers the name only, not the `[…]` suffix.
    pub span: Span,
}

impl RefPart {
    /// Unsubscripted part.
    pub fn plain(name: Name) -> Self {
        Self {
            name,
            subscripts: Vec::new(),
            span: Span::DUMMY,
        }
    }
}

/// A reference. Local references are a single part (grammar `local-reference`);
/// state references are `block.` followed by one or more parts — the split is
/// structural so an illegal dotted local reference cannot be represented.
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Reference {
    /// `name[subs]` — function parameter, local variable, or loop iterator.
    Local(RefPart),
    /// `block.a[subs]` — block state access (always via `block.`).
    State(Vec<RefPart>),
}

impl Reference {
    /// Unsubscripted local reference.
    pub fn local(name: Name) -> Self {
        Self::Local(RefPart::plain(name))
    }

    /// Unsubscripted single-part state reference `block.<name>`.
    pub fn state(name: Name) -> Self {
        Self::State(vec![RefPart::plain(name)])
    }
}

/// Binary operators with the normative precedence classes (S-3.3).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum BinaryOp {
    Pow,
    Mul,
    Div,
    Add,
    Sub,
    Lt,
    Gt,
    Le,
    Ge,
    Eq,
    Ne,
    And,
    Or,
}

/// Normative operator precedence classes, highest first (S-3.3). Any
/// cross-class mix must be explicitly parenthesized (trap T6).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum PrecedenceClass {
    Power,
    Multiplicative,
    Additive,
    Relational,
    Equality,
    LogicalAnd,
    LogicalOr,
}

/// Associativity of a precedence class.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Associativity {
    Left,
    Right,
}

impl BinaryOp {
    /// GALEC operator token.
    #[must_use]
    pub const fn token(self) -> &'static str {
        match self {
            Self::Pow => "^",
            Self::Mul => "*",
            Self::Div => "/",
            Self::Add => "+",
            Self::Sub => "-",
            Self::Lt => "<",
            Self::Gt => ">",
            Self::Le => "<=",
            Self::Ge => ">=",
            Self::Eq => "==",
            Self::Ne => "<>",
            Self::And => "and",
            Self::Or => "or",
        }
    }

    /// The operator's precedence class.
    #[must_use]
    pub const fn precedence_class(self) -> PrecedenceClass {
        match self {
            Self::Pow => PrecedenceClass::Power,
            Self::Mul | Self::Div => PrecedenceClass::Multiplicative,
            Self::Add | Self::Sub => PrecedenceClass::Additive,
            Self::Lt | Self::Gt | Self::Le | Self::Ge => PrecedenceClass::Relational,
            Self::Eq | Self::Ne => PrecedenceClass::Equality,
            Self::And => PrecedenceClass::LogicalAnd,
            Self::Or => PrecedenceClass::LogicalOr,
        }
    }
}

impl PrecedenceClass {
    /// Associativity of the class (`^` is right-to-left, all else left).
    #[must_use]
    pub const fn associativity(self) -> Associativity {
        match self {
            Self::Power => Associativity::Right,
            _ => Associativity::Left,
        }
    }
}

/// An if-expression: self-parenthesized with mandatory `else` (trap T12).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct IfExpression {
    /// `(condition, value)` pairs: the `if` branch followed by any `elseif`
    /// branches; must be non-empty (checked at whole-block construction).
    pub branches: Vec<(Expression, Expression)>,
    /// Mandatory `else` value — unrepresentable without one.
    pub else_value: Box<Expression>,
    /// Stronger target-neutral operation whose GALEC legalization is exactly
    /// `branches` plus `else_value` (SPEC_0034 GAL-033).
    correlation: Option<Box<BoundedSelection>>,
}

/// A checked bounded tensor selection retained beside its conforming GALEC
/// expansion. The reference contains the original runtime subscripts.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct BoundedSelection {
    reference: Reference,
    extents: Vec<u32>,
}

/// Failure to construct a bounded selection and its equivalent GALEC form.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum BoundedSelectionError {
    #[error("bounded selection requires one array reference part")]
    ReferenceShape,
    #[error("bounded selection requires one non-empty extent per subscript")]
    DimensionShape,
    #[error("bounded selection has no runtime subscript")]
    StaticSelection,
    #[error("bounded selection domain is too large")]
    DomainOverflow,
}

impl IfExpression {
    /// Construct an ordinary GALEC if-expression without a stronger
    /// target-neutral correlation.
    #[must_use]
    pub fn new(branches: Vec<(Expression, Expression)>, else_value: Expression) -> Self {
        Self {
            branches,
            else_value: Box::new(else_value),
            correlation: None,
        }
    }

    /// Construct a bounded selection together with its exhaustive,
    /// static-subscript GALEC legalization.
    pub fn bounded_selection(
        reference: Reference,
        extents: Vec<u32>,
    ) -> Result<Self, BoundedSelectionError> {
        let part =
            single_reference_part(&reference).ok_or(BoundedSelectionError::ReferenceShape)?;
        if extents.is_empty() || extents.len() != part.subscripts.len() || extents.contains(&0) {
            return Err(BoundedSelectionError::DimensionShape);
        }
        if part
            .subscripts
            .iter()
            .all(|index| matches!(index, Expression::Integer(_)))
        {
            return Err(BoundedSelectionError::StaticSelection);
        }
        let candidates = bounded_selection_indices(&extents)?
            .into_iter()
            .filter(|candidate| {
                part.subscripts
                    .iter()
                    .zip(candidate)
                    .all(|(index, candidate)| {
                        !matches!(index, Expression::Integer(found) if *found != i64::from(*candidate))
                    })
            })
            .collect::<Vec<_>>();
        let (fallback, branches) = candidates
            .split_last()
            .ok_or(BoundedSelectionError::DimensionShape)?;
        let branches = branches
            .iter()
            .map(|candidate| {
                let condition = part
                    .subscripts
                    .iter()
                    .zip(candidate)
                    .filter(|(index, _)| !matches!(index, Expression::Integer(_)))
                    .map(|(index, candidate)| {
                        Expression::binary(
                            BinaryOp::Eq,
                            index.clone(),
                            Expression::Integer(i64::from(*candidate)),
                        )
                    })
                    .reduce(|lhs, rhs| Expression::binary(BinaryOp::And, lhs, rhs))
                    .expect("bounded selection has a runtime subscript");
                (
                    condition,
                    Expression::Ref(reference_with_subscripts(&reference, candidate)),
                )
            })
            .collect();
        Ok(Self {
            branches,
            else_value: Box::new(Expression::Ref(reference_with_subscripts(
                &reference, fallback,
            ))),
            correlation: Some(Box::new(BoundedSelection { reference, extents })),
        })
    }

    #[must_use]
    pub fn bounded_selection_correlation(&self) -> Option<&BoundedSelection> {
        self.correlation.as_deref()
    }

    pub(crate) fn correlation_is_exact(&self) -> bool {
        let Some(selection) = &self.correlation else {
            return true;
        };
        Self::bounded_selection(selection.reference.clone(), selection.extents.clone()).is_ok_and(
            |expected| self.branches == expected.branches && self.else_value == expected.else_value,
        )
    }
}

impl BoundedSelection {
    #[must_use]
    pub const fn reference(&self) -> &Reference {
        &self.reference
    }

    #[must_use]
    pub fn extents(&self) -> &[u32] {
        &self.extents
    }
}

fn single_reference_part(reference: &Reference) -> Option<&RefPart> {
    match reference {
        Reference::Local(part) => Some(part),
        Reference::State(parts) if parts.len() == 1 => parts.first(),
        Reference::State(_) => None,
    }
}

fn reference_with_subscripts(reference: &Reference, indices: &[u32]) -> Reference {
    let mut result = reference.clone();
    let part = match &mut result {
        Reference::Local(part) => part,
        Reference::State(parts) => &mut parts[0],
    };
    part.subscripts = indices
        .iter()
        .map(|index| Expression::Integer(i64::from(*index)))
        .collect();
    result
}

fn bounded_selection_indices(extents: &[u32]) -> Result<Vec<Vec<u32>>, BoundedSelectionError> {
    const MAX_POINTS: usize = 1_000_000;
    let count = extents
        .iter()
        .try_fold(1_usize, |count, extent| count.checked_mul(*extent as usize));
    let count = count
        .filter(|count| *count <= MAX_POINTS)
        .ok_or(BoundedSelectionError::DomainOverflow)?;
    let mut result = Vec::with_capacity(count);
    let mut current = vec![1; extents.len()];
    loop {
        result.push(current.clone());
        let Some(axis) = (0..extents.len())
            .rev()
            .find(|axis| current[*axis] < extents[*axis])
        else {
            return Ok(result);
        };
        current[axis] += 1;
        current[axis + 1..].fill(1);
    }
}

/// A function call `name(args)`.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct FunctionCall {
    pub function: Name,
    pub arguments: Vec<Expression>,
}

/// GALEC expressions (G-3.1).
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Expression {
    /// Boolean literal.
    Bool(bool),
    /// Integer literal.
    Integer(i64),
    /// Real literal; templates emit mandatory decimal places and a signed
    /// exponent (trap T7). Whole-block construction rejects NaN/±inf.
    Real(f64),
    /// Local or state reference.
    Ref(Reference),
    /// Dimension query `size(reference, dim)`.
    Size {
        array: Reference,
        dimension: Box<Expression>,
    },
    /// Function call used as an expression (output-arity 1; validator).
    Call(FunctionCall),
    /// Explicit parenthesized expression.
    Paren(Box<Expression>),
    /// If-expression.
    If(IfExpression),
    /// Multi-dimension constructor `{…}`; nested constructors for matrices,
    /// row-major. Must be non-empty (checked at whole-block construction).
    Array(Vec<Expression>),
    /// Unary minus — grammar-limited to references (trap T4).
    Neg(Reference),
    /// `not (…)`; target templates always parenthesize the argument (trap T12).
    Not(Box<Expression>),
    /// Binary operation; the AST shape is the normative evaluation order
    /// (no re-association, trap T6).
    Binary {
        op: BinaryOp,
        lhs: Box<Expression>,
        rhs: Box<Expression>,
    },
}

impl Expression {
    /// Binary operation helper.
    pub fn binary(op: BinaryOp, lhs: Self, rhs: Self) -> Self {
        Self::Binary {
            op,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
        }
    }

    /// Negate a Real-typed expression without ever producing unary minus
    /// over a non-reference (trap T4): references become [`Expression::Neg`],
    /// literals fold, anything else becomes `(-1.0) * (expr)` per GAL-019.
    ///
    /// The product is the sign-exact rewrite: it maps `+0.0` to `-0.0` as
    /// negation does, while `0.0 - (+0.0)` is `+0.0`.
    #[must_use]
    pub fn negated_real(expr: Self) -> Self {
        match expr {
            Self::Ref(reference) => Self::Neg(reference),
            Self::Real(value) => Self::Real(-value),
            other => Self::binary(
                BinaryOp::Mul,
                Self::Real(-1.0),
                Self::Paren(Box::new(other)),
            ),
        }
    }

    /// Integer-typed counterpart of [`Expression::negated_real`], producing
    /// `0 - (expr)` for non-reference, non-literal operands. `i64::MIN` has
    /// no literal negation and also takes the `0 - (…)` form.
    #[must_use]
    pub fn negated_integer(expr: Self) -> Self {
        match expr {
            Self::Ref(reference) => Self::Neg(reference),
            Self::Integer(value) => match value.checked_neg() {
                Some(negated) => Self::Integer(negated),
                None => Self::integer_zero_minus(Self::Integer(value)),
            },
            other => Self::integer_zero_minus(other),
        }
    }

    /// The trap-T4 rewrite `0 - (expr)` for Integer-typed negation.
    fn integer_zero_minus(expr: Self) -> Self {
        Self::binary(BinaryOp::Sub, Self::Integer(0), Self::Paren(Box::new(expr)))
    }
}

/// Branch condition of an if-statement: Boolean expression or error-signal
/// check (§3.10 §1.4).
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Condition {
    Expression(Expression),
    SignalCheck(SignalCheck),
}

/// The listed part of a signal check: `[not] in s1, s2, …`.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct SignalTest {
    /// `not in …` — test the in-reachable set MINUS the listed signals.
    pub negated: bool,
    /// Listed signal names; must be non-empty (checked at construction).
    pub signals: Vec<Identifier>,
}

/// Error-signal check `signal [closure] [[not] in s1, …] [or expr]`.
/// Checking is catching: satisfied checks unset their test set (trap T10).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct SignalCheck {
    /// Optional signal-closure variable capturing the caught signals.
    pub closure: Option<Identifier>,
    /// Optional restriction; `None` = unrestricted check.
    pub test: Option<SignalTest>,
    /// Optional `or expr` fallback condition.
    pub fallback: Option<Expression>,
}

/// One `if`/`elseif` branch of an if-statement.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct IfBranch {
    pub condition: Condition,
    pub body: Vec<Spanned<Statement>>,
    /// Source span covering the branch's body statements (D11). The `if`/
    /// `elseif` keyword and the condition are not spanned in M1 (the condition
    /// is an unspanned expression / signal-check), so this is the union of the
    /// body statement spans, or [`Span::DUMMY`] for an empty body.
    pub span: Span,
}

/// `if … then … [elseif … then …]* [else …] end if;`.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct IfStatement {
    /// `if` branch plus `elseif` branches; must be non-empty (construction).
    pub branches: Vec<IfBranch>,
    /// Optional `else` branch (statements may be empty).
    pub else_body: Option<Vec<Spanned<Statement>>>,
    /// Stronger target-neutral operation whose GALEC legalization is exactly
    /// `branches` plus `else_body` (SPEC_0034 GAL-033).
    correlation: Option<Box<BoundedStore>>,
}

/// A checked bounded element store retained beside its conforming GALEC
/// expansion: `target[s1, …, sn] := value` where every axis with an extent
/// is enumerated over `1..=extent` and every other axis keeps its written
/// subscript. A coordinate tuple outside the enumerated extents stores into
/// the all-maximum (residual) element.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct BoundedStore {
    target: Reference,
    extents: Vec<Option<u32>>,
    value: Expression,
    span: Span,
}

/// Failure to construct a bounded store and its equivalent GALEC form.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum BoundedStoreError {
    #[error("bounded store requires one array reference part")]
    ReferenceShape,
    #[error("bounded store requires one optional non-empty extent per subscript")]
    DimensionShape,
    #[error("bounded store has fewer than two candidate elements")]
    SingleCandidate,
    #[error("bounded store domain is too large")]
    DomainOverflow,
}

impl IfStatement {
    /// Construct an ordinary GALEC if-statement without a stronger
    /// target-neutral correlation.
    #[must_use]
    pub fn new(branches: Vec<IfBranch>, else_body: Option<Vec<Spanned<Statement>>>) -> Self {
        Self {
            branches,
            else_body,
            correlation: None,
        }
    }

    /// Construct a bounded element store together with its exhaustive,
    /// static-subscript GALEC legalization: one branch per enumerated
    /// coordinate tuple in row-major order except the all-maximum one, which
    /// the `else` branch stores through. Each branch tests every enumerated
    /// subscript for equality with its coordinate. At most `max_candidates`
    /// tuples are enumerated; a single candidate is no selection at all and
    /// is refused, so its caller writes the one element outright.
    pub fn bounded_store(
        target: Reference,
        extents: Vec<Option<u32>>,
        value: Expression,
        span: Span,
        max_candidates: usize,
    ) -> Result<Self, BoundedStoreError> {
        let part = single_reference_part(&target).ok_or(BoundedStoreError::ReferenceShape)?;
        if extents.len() != part.subscripts.len() || extents.contains(&Some(0)) {
            return Err(BoundedStoreError::DimensionShape);
        }
        let axes = extents
            .iter()
            .enumerate()
            .filter_map(|(axis, extent)| extent.map(|extent| (axis, extent)))
            .collect::<Vec<_>>();
        let count = axes
            .iter()
            .try_fold(1_usize, |count, (_, extent)| {
                count.checked_mul(*extent as usize)
            })
            .filter(|count| *count <= max_candidates)
            .ok_or(BoundedStoreError::DomainOverflow)?;
        if count < 2 {
            return Err(BoundedStoreError::SingleCandidate);
        }
        // Row-major mixed-radix decoding: the last enumerated axis is the
        // least significant digit and ordinal `count - 1` is the residual.
        let decode = |ordinal: usize| {
            let mut remaining = ordinal;
            let mut coordinate = vec![0_i64; axes.len()];
            for (slot, (_, extent)) in coordinate.iter_mut().zip(&axes).rev() {
                *slot = (remaining % *extent as usize) as i64 + 1;
                remaining /= *extent as usize;
            }
            coordinate
        };
        let store = |coordinate: &[i64]| {
            let mut reference = target.clone();
            let part = match &mut reference {
                Reference::Local(part) => part,
                Reference::State(parts) => &mut parts[0],
            };
            for ((axis, _), index) in axes.iter().zip(coordinate) {
                part.subscripts[*axis] = Expression::Integer(*index);
            }
            vec![Spanned {
                node: Statement::Assignment {
                    target: reference,
                    value: value.clone(),
                },
                span,
            }]
        };
        let branches = (0..count - 1)
            .map(|ordinal| {
                let coordinate = decode(ordinal);
                let condition = axes
                    .iter()
                    .zip(&coordinate)
                    .map(|((axis, _), index)| {
                        Expression::binary(
                            BinaryOp::Eq,
                            part.subscripts[*axis].clone(),
                            Expression::Integer(*index),
                        )
                    })
                    .reduce(|lhs, rhs| Expression::binary(BinaryOp::And, lhs, rhs))
                    .expect("a bounded store enumerates at least one axis");
                IfBranch {
                    condition: Condition::Expression(condition),
                    body: store(&coordinate),
                    span,
                }
            })
            .collect();
        let else_body = Some(store(&decode(count - 1)));
        Ok(Self {
            branches,
            else_body,
            correlation: Some(Box::new(BoundedStore {
                target,
                extents,
                value,
                span,
            })),
        })
    }

    #[must_use]
    pub fn bounded_store_correlation(&self) -> Option<&BoundedStore> {
        self.correlation.as_deref()
    }

    /// Rewrite a bounded store through its target and value, then rebuild
    /// its expansion from them, so the expansion and its correlation cannot
    /// disagree. `rewrite` must act on expressions compositionally, as an
    /// in-place rewrite of the branches would. Returns `false` and changes
    /// nothing when the statement carries no correlation or the rewritten
    /// store no longer has the same shape; the caller then rewrites the
    /// branches of an ordinary if-statement.
    pub fn rewrite_bounded_store(
        &mut self,
        rewrite: impl FnOnce(&mut Reference, &mut Expression),
    ) -> bool {
        let Some(store) = &self.correlation else {
            return false;
        };
        let (mut target, mut value) = (store.target.clone(), store.value.clone());
        rewrite(&mut target, &mut value);
        match Self::bounded_store(target, store.extents.clone(), value, store.span, usize::MAX) {
            Ok(rebuilt) => {
                *self = rebuilt;
                true
            }
            Err(_) => {
                self.correlation = None;
                false
            }
        }
    }

    pub(crate) fn correlation_is_exact(&self) -> bool {
        let Some(store) = &self.correlation else {
            return true;
        };
        Self::bounded_store(
            store.target.clone(),
            store.extents.clone(),
            store.value.clone(),
            store.span,
            usize::MAX,
        )
        .is_ok_and(|expected| {
            self.branches == expected.branches && self.else_body == expected.else_body
        })
    }
}

impl BoundedStore {
    /// The stored reference with its original subscripts.
    #[must_use]
    pub const fn target(&self) -> &Reference {
        &self.target
    }

    /// Per subscript: the enumerated extent, or `None` when the axis keeps
    /// its written subscript.
    #[must_use]
    pub fn extents(&self) -> &[Option<u32>] {
        &self.extents
    }

    #[must_use]
    pub const fn value(&self) -> &Expression {
        &self.value
    }
}

/// `for i in start[:step]:stop loop … end for;` with statically-evaluated
/// integer bounds (trap T11).
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct ForLoop {
    /// Optional loop-iterator declaration (optional per the grammar).
    pub iterator: Option<Name>,
    pub start: Expression,
    pub step: Option<Expression>,
    pub stop: Expression,
    pub body: Vec<Spanned<Statement>>,
    /// Stronger target-neutral operation whose GALEC legalization is exactly
    /// this loop, in the shape [`IfExpression::correlation`] already uses for
    /// bounded selections. Never serialized: the checked Algorithm Code a
    /// target renders is the legalization, and a target that understands the
    /// operation reaches it through [`ForLoop::row_contraction`] instead.
    #[serde(skip)]
    correlation: Option<Box<RowContraction>>,
}

/// A contraction that accumulates a whole tensor row, retained beside the
/// loop nest that is its GALEC legalization:
///
/// ```text
/// for <row> in 1:count loop
///   <target>[<row>] := 0.0;
///   for <iterator> in 1:extent loop
///     <target>[<row>] := <target>[<row>] + <scale> * <source>[<iterator>][<row>];
///   end for;
/// end for;
/// ```
///
/// The contraction node that issued the nest knows three things about it that
/// no reader of those statements does, and all three travel here:
///
/// * `target` names a temporary that node declared for this nest alone, so it
///   aliases neither operand and may be written more than once;
/// * the coefficient is constant in `row` and evaluates no call and no
///   comparison, so a target may hoist it out of the row; and
/// * the right operand addresses one run of `count` elements per `iterator`.
///
/// Together they license the row-at-a-time emission: zero the whole run, then
/// add each `iterator`'s scaled source row into it. For a fixed `row` the
/// products are the same in the same ascending `iterator` order, so the
/// interleaving is bit-preserving.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct RowContraction {
    target: Name,
    count: u32,
    iterator: Name,
    extent: u32,
    coefficient: Expression,
    source: RefPart,
}

impl RowContraction {
    /// Attest a row contraction. Only the contraction node that issues the
    /// nest may call this: the aliasing, purity and run facts above are its
    /// construction-time knowledge, and nothing downstream re-derives them.
    #[must_use]
    pub fn new(
        target: Name,
        count: u32,
        iterator: Name,
        extent: u32,
        coefficient: Expression,
        source: RefPart,
    ) -> Self {
        Self {
            target,
            count,
            iterator,
            extent,
            coefficient,
            source,
        }
    }

    /// The intermediate run the nest accumulates into.
    #[must_use]
    pub fn target(&self) -> &Name {
        &self.target
    }

    /// Elements in that run.
    #[must_use]
    pub fn count(&self) -> u32 {
        self.count
    }

    /// The contracted index the inner loop runs over.
    #[must_use]
    pub fn iterator(&self) -> &Name {
        &self.iterator
    }

    /// Values contracted over.
    #[must_use]
    pub fn extent(&self) -> u32 {
        self.extent
    }

    /// Original coefficient, before the generic loop body can be rewritten.
    #[must_use]
    pub fn coefficient(&self) -> &Expression {
        &self.coefficient
    }

    /// Original source element access, including its contracted and row indices.
    #[must_use]
    pub fn source(&self) -> &RefPart {
        &self.source
    }
}

impl Statement {
    /// A bounded `for` statement over `loop_`.
    #[must_use]
    pub fn for_loop(loop_: ForLoop) -> Self {
        Self::For(Box::new(loop_))
    }
}

impl ForLoop {
    /// Beta 2 §3.5(3) chooses the direction from the inclusive endpoints.
    /// Equal endpoints run once in the descending direction. An explicit
    /// step must have the same sign as the inferred step.
    #[must_use]
    pub fn iteration_step(start: i64, stop: i64, explicit: Option<i64>) -> Option<i64> {
        let direction = if start < stop { 1 } else { -1 };
        let step = explicit.unwrap_or(direction);
        (step.signum() == direction).then_some(step)
    }

    /// An ordinary bounded loop, with no stronger operation beside it.
    #[must_use]
    pub fn new(
        iterator: Option<Name>,
        start: Expression,
        step: Option<Expression>,
        stop: Expression,
        body: Vec<Spanned<Statement>>,
    ) -> Self {
        Self {
            iterator,
            start,
            step,
            stop,
            body,
            correlation: None,
        }
    }

    /// The same loop, carrying the row contraction it legalizes.
    #[must_use]
    pub fn with_row_contraction(mut self, correlation: RowContraction) -> Self {
        self.correlation = Some(Box::new(correlation));
        self
    }

    /// The row contraction this loop legalizes, if it is one.
    #[must_use]
    pub fn row_contraction(&self) -> Option<&RowContraction> {
        self.correlation.as_deref()
    }
}

/// Target of a `limit` statement.
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum LimitTarget {
    /// `limit block;` — excluded where the write set is not proven.
    SelfState,
    /// Limit one referenced entity (variable or component).
    Reference(Reference),
}

/// GALEC statements, including error signaling (§3.10).
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum Statement {
    /// `reference := expression;`
    Assignment {
        target: Reference,
        value: Expression,
    },
    /// `(r1, …, rn) := call;` — the only way to bind multi-output calls.
    /// The target list may be empty (`() := f();`).
    MultiAssignment {
        targets: Vec<Reference>,
        call: FunctionCall,
    },
    /// Bare call statement (procedures / discarded outputs).
    Call(FunctionCall),
    /// If statement (conditions may be signal checks).
    If(IfStatement),
    /// Bounded for loop. Boxed: the loop is by far the largest statement,
    /// and inlining it would make every other statement pay for it.
    For(Box<ForLoop>),
    /// `limit t1, t2, …;` — saturate ranged entities (trap T3). Whole-block
    /// construction requires at least one target.
    Limit(Vec<LimitTarget>),
    /// Error-signal statement `signal s1, s2, …;` — sets signals and/or
    /// re-raises closures. Whole-block construction requires at least one
    /// identifier.
    Signal(Vec<Identifier>),
}

#[cfg(test)]
mod negation_tests {
    use super::*;

    #[test]
    fn real_negation_of_an_expression_is_the_sign_exact_product() {
        let operand = Expression::binary(
            BinaryOp::Add,
            Expression::Ref(Reference::local(Name::ident("a"))),
            Expression::Real(1.0),
        );
        assert_eq!(
            Expression::negated_real(operand.clone()),
            Expression::binary(
                BinaryOp::Mul,
                Expression::Real(-1.0),
                Expression::Paren(Box::new(operand)),
            )
        );
        let reference = Reference::local(Name::ident("a"));
        assert_eq!(
            Expression::negated_real(Expression::Ref(reference.clone())),
            Expression::Neg(reference)
        );
        let Expression::Real(folded) = Expression::negated_real(Expression::Real(0.0)) else {
            panic!("a literal negation folds");
        };
        assert_eq!(folded.to_bits(), (-0.0_f64).to_bits());
    }
}

#[cfg(test)]
mod bounded_selection_tests {
    use super::*;

    fn dynamic_reference() -> Reference {
        Reference::Local(RefPart {
            name: Name::ident("samples"),
            subscripts: vec![Expression::Ref(Reference::local(Name::ident("index")))],
            span: Span::DUMMY,
        })
    }

    #[test]
    fn bounded_selection_owns_exact_static_expansion() {
        let mut selection = IfExpression::bounded_selection(dynamic_reference(), vec![3])
            .expect("valid bounded selection");
        assert_eq!(selection.branches.len(), 2);
        assert_eq!(
            selection.else_value,
            Box::new(Expression::Ref(Reference::Local(RefPart {
                name: Name::ident("samples"),
                subscripts: vec![Expression::Integer(3)],
                span: Span::DUMMY,
            })))
        );
        assert!(selection.correlation_is_exact());

        *selection.else_value = Expression::Integer(0);
        assert!(!selection.correlation_is_exact());
    }

    #[test]
    fn malformed_bounded_selections_are_unconstructable() {
        assert_eq!(
            IfExpression::bounded_selection(dynamic_reference(), vec![]),
            Err(BoundedSelectionError::DimensionShape)
        );
        assert_eq!(
            IfExpression::bounded_selection(
                Reference::Local(RefPart {
                    name: Name::ident("samples"),
                    subscripts: vec![Expression::Integer(1)],
                    span: Span::DUMMY,
                }),
                vec![3],
            ),
            Err(BoundedSelectionError::StaticSelection)
        );
    }

    fn local(name: &str) -> Expression {
        Expression::Ref(Reference::local(Name::ident(name)))
    }

    fn grid(subscripts: Vec<Expression>) -> Reference {
        Reference::Local(RefPart {
            name: Name::ident("grid"),
            subscripts,
            span: Span::DUMMY,
        })
    }

    /// `grid[i, k] := v` with the loop axis kept and `k` enumerated over 3:
    /// two branches testing `k` alone, and the residual `grid[i, 3]`.
    #[test]
    fn bounded_store_owns_exact_static_expansion() {
        let mut store = IfStatement::bounded_store(
            grid(vec![local("i"), local("k")]),
            vec![None, Some(3)],
            local("v"),
            Span::DUMMY,
            4096,
        )
        .expect("valid bounded store");
        assert_eq!(store.branches.len(), 2);
        assert_eq!(
            store.branches[1].condition,
            Condition::Expression(Expression::binary(
                BinaryOp::Eq,
                local("k"),
                Expression::Integer(2)
            ))
        );
        assert_eq!(
            store.else_body,
            Some(vec![Spanned::dummy(Statement::Assignment {
                target: grid(vec![local("i"), Expression::Integer(3)]),
                value: local("v"),
            })])
        );
        assert!(store.correlation_is_exact());

        store.branches.pop();
        assert!(!store.correlation_is_exact());
    }

    #[test]
    fn a_rewritten_bounded_store_rebuilds_its_expansion() {
        let mut store = IfStatement::bounded_store(
            grid(vec![local("k")]),
            vec![Some(2)],
            local("v"),
            Span::DUMMY,
            4096,
        )
        .expect("valid bounded store");
        assert!(store.rewrite_bounded_store(|target, value| {
            *target = Reference::Local(RefPart {
                name: Name::ident("snapshot"),
                subscripts: vec![local("m")],
                span: Span::DUMMY,
            });
            *value = local("w");
        }));
        assert!(store.correlation_is_exact());
        assert_eq!(
            store.branches[0].condition,
            Condition::Expression(Expression::binary(
                BinaryOp::Eq,
                local("m"),
                Expression::Integer(1)
            ))
        );
        assert!(
            !IfStatement::new(store.branches.clone(), store.else_body.clone())
                .rewrite_bounded_store(|_, _| {})
        );
    }

    #[test]
    fn malformed_bounded_stores_are_unconstructable() {
        let store = |extents, max| {
            IfStatement::bounded_store(
                grid(vec![local("k")]),
                extents,
                local("v"),
                Span::DUMMY,
                max,
            )
        };
        assert_eq!(store(vec![], 4096), Err(BoundedStoreError::DimensionShape));
        assert_eq!(
            store(vec![Some(0)], 4096),
            Err(BoundedStoreError::DimensionShape)
        );
        assert_eq!(
            store(vec![Some(1)], 4096),
            Err(BoundedStoreError::SingleCandidate)
        );
        assert_eq!(
            store(vec![None], 4096),
            Err(BoundedStoreError::SingleCandidate)
        );
        assert_eq!(
            store(vec![Some(5)], 4),
            Err(BoundedStoreError::DomainOverflow)
        );
    }
}
