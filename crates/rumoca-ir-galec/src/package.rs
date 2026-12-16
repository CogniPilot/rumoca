//! Opaque checked Algorithm Code data.
//!
//! Raw syntax trees are accepted only at [`CheckedAlgorithmBlock::construct`],
//! which closes the whole-root language invariants. The projection package
//! adds only target-neutral semantic correlations that are not recoverable
//! from the block itself. Artifact identities, filenames, checksums, XML
//! hierarchy, target types, and representation structure belong to target
//! templates and the generic artifact graph.

use crate::ast::{InterfaceKind, ProtectedKind, ScalarType, TypeRef};
use serde::Serialize;

/// Failure to close a block or its projection metadata.
#[derive(Debug, Clone, PartialEq, thiserror::Error)]
pub enum PackageError {
    #[error("checked GALEC block is invalid: {0}")]
    Block(String),
    #[error("block and metadata declare different variable counts ({block} != {metadata})")]
    VariableCount { block: usize, metadata: usize },
    #[error("clock variable `{0}` is not a scalar Real constant")]
    InvalidClockReference(String),
}

/// Opaque proof that one Algorithm Code block passed whole-root validation.
#[derive(Debug, Clone, Serialize)]
#[serde(transparent)]
pub struct CheckedAlgorithmBlock(crate::Block);

impl CheckedAlgorithmBlock {
    pub fn construct(block: crate::Block) -> Result<Self, PackageError> {
        if let Err(diagnostics) = crate::validate(&block) {
            return Err(PackageError::Block(
                diagnostics
                    .into_iter()
                    .map(|diagnostic| diagnostic.to_string())
                    .collect::<Vec<_>>()
                    .join("; "),
            ));
        }
        Ok(Self(block))
    }

    #[must_use]
    pub fn block(&self) -> &crate::Block {
        &self.0
    }
}

/// How much of the source CALL structure the emitted artifact keeps.
///
/// Inlining is information-PRESERVING. Substituting a callee's body moves a
/// contraction; it does not stop it being a contraction, and its shape, index
/// sets and structure arrive intact. It reorders no floating-point operation,
/// so every setting computes bit-identical values. What it costs is flash per
/// duplicated site, compile time, and a flatter artifact to read. What it buys
/// is the marshalling at each boundary and, decisively, the call chain itself:
/// a caller and any transitive callee are refused a shared storage class, so
/// the chain is the working-memory floor until inlining removes it.
///
/// Because nothing structural is lost, this axis has a permissive default and
/// does NOT taint the artifact for the certification path. Traceability is
/// preserved by construction rather than by declining: a substituted statement
/// keeps its own span and its temporaries extend their provenance path.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum InlinePolicy {
    /// Every call the GALEC ABI can represent stays a call, whatever the model
    /// asks for. The emitted functions are exactly the model's functions.
    ///
    /// The default, so a caller that passes no setting gets the artifact a
    /// compiler with no dial emits. That is not a claim that keeping every
    /// boundary is better; it is the rule that a structural decision is taken
    /// deliberately or not at all.
    #[default]
    None,
    /// Only what a function's own `annotation(Inline = true)` or
    /// `LateInline = true` asks for.
    Annotated,
    /// Annotated requests, plus the call sites the cost model decides pay for
    /// themselves.
    CostModel,
    /// Every call site the legality rules allow.
    All,
}

impl InlinePolicy {
    /// Spelling used on the command line and in the emitted disclosure.
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::None => "none",
            Self::Annotated => "annotated",
            Self::CostModel => "cost-model",
            Self::All => "all",
        }
    }
}

/// Whether a tensor operation may be expanded into per-element statements.
///
/// Scalarization is information-DESTROYING, and it is the one transform in
/// this compiler that is. Index sets, symmetry, bandedness and the tensor
/// identity itself are gone the moment a contraction becomes N statements, and
/// nothing downstream can recover them except a recognizer guessing from
/// emitted shapes. Every category of measured waste this campaign found
/// (structural zeros computed and then eliminated, `identity(3)` evaluated per
/// element, loop-invariant recomputation, structurally duplicate DAE nodes) is
/// downstream of an expansion that did not have to happen.
///
/// So the default declines, and any other setting TAINTS the artifact as
/// outside the certification path and says so in the emitted header.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ScalarizePolicy {
    /// A tensor operation stays one operation. The default, and the only
    /// setting that keeps every structural right the model carried.
    #[default]
    Never,
    /// Expand where a cost model decides the per-element form is cheaper.
    CostModel,
    /// Expand every tensor operation.
    All,
}

impl ScalarizePolicy {
    /// Spelling used on the command line and in the emitted disclosure.
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Never => "never",
            Self::CostModel => "cost-model",
            Self::All => "all",
        }
    }
}

/// The two independent axes an emission runs under.
///
/// They are separate because they differ in kind, not in degree: inlining
/// changes call structure and preserves information, scalarization changes
/// data structure and destroys it. Bundling them into one dial would make a
/// user who wants inlined code that KEEPS its tensors unable to ask for it,
/// and that combination is the one this compiler is uniquely able to emit.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, Serialize)]
pub struct EmissionPolicy {
    pub inline: InlinePolicy,
    pub scalarize: ScalarizePolicy,
}

impl EmissionPolicy {
    /// Every boundary and every tensor kept: the fully structured emission.
    #[must_use]
    pub const fn reviewable() -> Self {
        Self {
            inline: InlinePolicy::None,
            scalarize: ScalarizePolicy::Never,
        }
    }

    /// The cost model may collapse call sites; tensors stay tensors.
    #[must_use]
    pub const fn balanced() -> Self {
        Self {
            inline: InlinePolicy::CostModel,
            scalarize: ScalarizePolicy::Never,
        }
    }

    /// Collapse every call site and expand every tensor: the CasADi shape.
    #[must_use]
    pub const fn flat() -> Self {
        Self {
            inline: InlinePolicy::All,
            scalarize: ScalarizePolicy::All,
        }
    }

    /// Whether an artifact built under this pair stays eligible for the
    /// certification path.
    ///
    /// Only the scalarization axis can take eligibility away. Inlining moves
    /// arithmetic between functions while keeping its span, its provenance
    /// path and its structure; scalarization deletes the structural artifact a
    /// reviewer and a sparsity argument both depend on.
    #[must_use]
    pub const fn is_certifiable(self) -> bool {
        matches!(self.scalarize, ScalarizePolicy::Never)
    }

    /// Whether this pair emits the fully structured artifact, with every call
    /// boundary and every tensor operation the model wrote still present.
    ///
    /// This is the one setting that needs no disclosure, because there is
    /// nothing to disclose: what was emitted is what the model declared.
    #[must_use]
    pub const fn keeps_every_structure(self) -> bool {
        matches!(self.inline, InlinePolicy::None) && self.is_certifiable()
    }
}

/// One dependent parameter whose defining call was evaluated while the code
/// was generated and emitted as a literal.
///
/// SPEC_0034 GAL-017 lets `Startup` call builtins only, so a parameter bound
/// to a Modelica function call reaches the block as a value rather than as the
/// call that produced it. The call is then absent from every emitted artifact,
/// which is why the correlation is recorded here: the package states which
/// block variable was folded and which function it was folded from, without
/// any generated code having to carry a comment.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ConstantFoldedParameter {
    /// Block variable the folded value is assigned to.
    pub variable: String,
    /// Modelica function whose call the value was folded from.
    pub folded_from: String,
    /// Scalars the folded value carries.
    pub scalars: usize,
}

/// Checked GALEC block plus target-neutral projection correlations.
#[derive(Debug, Clone, Serialize)]
pub struct AlgorithmCodePackage {
    block: CheckedAlgorithmBlock,
    variable_nominals: Vec<Option<f64>>,
    /// One-based ordinal in the block declaration order.
    clock_variable_ordinal: usize,
    constant_folded_parameters: Vec<ConstantFoldedParameter>,
    /// The emission policy this package was projected under.
    ///
    /// Carried on the package rather than recomputed by a target, because a
    /// target cannot see the projection's flags and an artifact that has to
    /// disclose how it was built must not be able to disagree with the run
    /// that built it.
    emission_policy: EmissionPolicy,
}

impl AlgorithmCodePackage {
    pub fn construct(
        mut block: crate::Block,
        variable_nominals: Vec<Option<f64>>,
        clock_variable_name: &str,
    ) -> Result<Self, PackageError> {
        let [startup, recalibrate, do_step] =
            crate::validate::derive_generated_signal_clauses(&mut block);
        block.startup.signals = startup;
        block.recalibrate.signals = recalibrate;
        block.do_step.signals = do_step;
        let block = CheckedAlgorithmBlock::construct(block)?;
        let declarations = block_declarations(block.block());
        if declarations.len() != variable_nominals.len() {
            return Err(PackageError::VariableCount {
                block: declarations.len(),
                metadata: variable_nominals.len(),
            });
        }
        let clock_variable_ordinal = clock_ordinal(block.block(), clock_variable_name)
            .ok_or_else(|| PackageError::InvalidClockReference(clock_variable_name.to_owned()))?;
        Ok(Self {
            block,
            variable_nominals,
            clock_variable_ordinal,
            constant_folded_parameters: Vec::new(),
            emission_policy: EmissionPolicy::reviewable(),
        })
    }

    /// Record which dependent parameters reached the block as folded values.
    #[must_use]
    pub fn with_constant_folded_parameters(
        mut self,
        parameters: Vec<ConstantFoldedParameter>,
    ) -> Self {
        self.constant_folded_parameters = parameters;
        self
    }

    /// Record the emission policy the projection ran under.
    #[must_use]
    pub const fn with_emission_policy(mut self, policy: EmissionPolicy) -> Self {
        self.emission_policy = policy;
        self
    }

    /// The emission policy this package was projected under.
    #[must_use]
    pub const fn emission_policy(&self) -> EmissionPolicy {
        self.emission_policy
    }

    #[must_use]
    pub fn block(&self) -> &crate::Block {
        self.block.block()
    }

    #[must_use]
    pub const fn checked_block(&self) -> &CheckedAlgorithmBlock {
        &self.block
    }

    #[must_use]
    pub fn variable_nominals(&self) -> &[Option<f64>] {
        &self.variable_nominals
    }

    #[must_use]
    pub const fn clock_variable_ordinal(&self) -> usize {
        self.clock_variable_ordinal
    }

    #[must_use]
    pub fn constant_folded_parameters(&self) -> &[ConstantFoldedParameter] {
        &self.constant_folded_parameters
    }
}

fn block_declarations(block: &crate::Block) -> Vec<&crate::ast::VariableDeclaration> {
    block
        .interface
        .iter()
        .map(|variable| &variable.decl)
        .chain(block.protected.iter().map(|variable| &variable.decl))
        .collect()
}

fn clock_ordinal(block: &crate::Block, name: &str) -> Option<usize> {
    block
        .interface
        .iter()
        .map(|variable| {
            (
                &variable.decl,
                matches!(variable.kind, InterfaceKind::TunableParameter),
            )
        })
        .chain(block.protected.iter().map(|variable| {
            (
                &variable.decl,
                matches!(variable.kind, ProtectedKind::Constant),
            )
        }))
        .enumerate()
        .find_map(|(index, (declaration, constant))| {
            let scalar_real = matches!(declaration.ty, TypeRef::Primitive(ScalarType::Real))
                && declaration.dimensions.is_empty();
            (constant && scalar_real && declaration.name.lexeme() == name).then_some(index + 1)
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast as galec;

    fn call(name: &str) -> galec::Spanned<galec::Statement> {
        galec::Spanned::dummy(galec::Statement::Call(galec::FunctionCall {
            function: galec::Name::ident(name),
            arguments: Vec::new(),
        }))
    }

    fn function(
        name: &str,
        statements: Vec<galec::Spanned<galec::Statement>>,
    ) -> galec::UserFunction {
        galec::UserFunction {
            kind: galec::FunctionKind::Stateless,
            name: galec::Name::ident(name),
            signals: Vec::new(),
            parameters: Vec::new(),
            locals: Vec::new(),
            statements,
            span: rumoca_core::Span::DUMMY,
        }
    }

    #[test]
    fn generated_signal_clauses_propagate_once_in_callee_first_order() {
        let mut block = galec::Block::new(galec::Name::ident("SignalClosure"));
        block.protected = vec![galec::ProtectedEntity {
            kind: galec::ProtectedKind::Constant,
            decl: galec::VariableDeclaration::scalar(
                galec::ScalarType::Real,
                galec::Name::ident("period"),
            ),
            start: Some(galec::Expression::Real(0.01)),
        }];
        block.protected_functions = vec![
            function("caller", vec![call("callee")]),
            function(
                "callee",
                vec![galec::Spanned::dummy(galec::Statement::Signal(vec![
                    galec::Identifier::new("INVALID_ARGUMENT"),
                ]))],
            ),
        ];
        block.do_step.statements = vec![call("caller")];

        let package = AlgorithmCodePackage::construct(block, vec![None], "period")
            .expect("generated signal clauses must close before validation");
        let block = package.block();
        assert_eq!(
            block.do_step.signals,
            vec![galec::PredefinedSignal::InvalidArgument]
        );
        for function in &block.protected_functions {
            assert_eq!(
                function.signals,
                vec![galec::Identifier::new("INVALID_ARGUMENT")]
            );
        }
    }

    #[test]
    fn checked_block_rejects_a_mutated_bounded_selection_expansion() {
        let mut block = galec::Block::new(galec::Name::ident("SelectionIntegrity"));
        let mut samples = galec::VariableDeclaration::scalar(
            galec::ScalarType::Real,
            galec::Name::ident("samples"),
        );
        samples.dimensions = vec![galec::Dimension::Expr(galec::Expression::Integer(3))];
        block.do_step.locals = vec![
            samples,
            galec::VariableDeclaration::scalar(
                galec::ScalarType::Integer,
                galec::Name::ident("index"),
            ),
            galec::VariableDeclaration::scalar(
                galec::ScalarType::Real,
                galec::Name::ident("selected"),
            ),
        ];
        let reference = galec::Reference::Local(galec::RefPart {
            name: galec::Name::ident("samples"),
            subscripts: vec![galec::Expression::Ref(galec::Reference::local(
                galec::Name::ident("index"),
            ))],
            span: rumoca_core::Span::DUMMY,
        });
        let mut selection = galec::IfExpression::bounded_selection(reference, vec![3])
            .expect("valid bounded selection");
        *selection.else_value = galec::Expression::Ref(galec::Reference::Local(galec::RefPart {
            name: galec::Name::ident("samples"),
            subscripts: vec![galec::Expression::Integer(1)],
            span: rumoca_core::Span::DUMMY,
        }));
        block.do_step.statements = vec![galec::Spanned::dummy(galec::Statement::Assignment {
            target: galec::Reference::local(galec::Name::ident("selected")),
            value: galec::Expression::If(selection),
        })];

        let error = CheckedAlgorithmBlock::construct(block)
            .expect_err("a stale correlation must fail checked construction");
        assert!(error.to_string().contains("EG041"), "{error}");
    }

    #[test]
    fn checked_block_rejects_a_mutated_bounded_store_expansion() {
        let mut block = galec::Block::new(galec::Name::ident("StoreIntegrity"));
        let mut samples = galec::VariableDeclaration::scalar(
            galec::ScalarType::Real,
            galec::Name::ident("samples"),
        );
        samples.dimensions = vec![galec::Dimension::Expr(galec::Expression::Integer(3))];
        block.do_step.locals = vec![
            samples,
            galec::VariableDeclaration::scalar(
                galec::ScalarType::Integer,
                galec::Name::ident("index"),
            ),
        ];
        let local =
            |name: &str| galec::Expression::Ref(galec::Reference::local(galec::Name::ident(name)));
        let target = galec::Reference::Local(galec::RefPart {
            name: galec::Name::ident("samples"),
            subscripts: vec![local("index")],
            span: rumoca_core::Span::DUMMY,
        });
        let mut store = galec::IfStatement::bounded_store(
            target,
            vec![Some(3)],
            galec::Expression::Real(1.0),
            rumoca_core::Span::DUMMY,
            4096,
        )
        .expect("valid bounded store");
        store.else_body = Some(Vec::new());
        block.do_step.statements = vec![
            galec::Spanned::dummy(galec::Statement::Assignment {
                target: galec::Reference::local(galec::Name::ident("index")),
                value: galec::Expression::Integer(2),
            }),
            galec::Spanned::dummy(galec::Statement::If(store)),
        ];

        let error = CheckedAlgorithmBlock::construct(block)
            .expect_err("a stale correlation must fail checked construction");
        assert!(error.to_string().contains("EG042"), "{error}");
    }
}
