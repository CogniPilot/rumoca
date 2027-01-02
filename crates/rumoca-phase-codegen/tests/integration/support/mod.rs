//! Shared by the GALEC C integration tests; `src/codegen/solve_render_fixture_tests.rs`
//! is the unit-test copy. Keep the two in step.
//!
//! Render a hand-built GALEC block the way the shipped C targets do (#483):
//! refine it into a Solve algorithm block under the targets' binary32/signed32
//! profile, then render with both the Algorithm Code view (header ABI, symbol
//! policy) and the Solve view (method and function bodies).

use rumoca_ir_galec::ast as galec;
use rumoca_ir_galec::package::{AlgorithmCodePackage, CheckedAlgorithmBlock};
use rumoca_ir_solve::{SolveArithmeticProfile, SolveIntegerDomain, SolveRealFormat};
use rumoca_phase_codegen::AlgorithmCodeTemplateRenderer;

/// The name the package's clock reference uses when a fixture declares no
/// scalar Real constant of its own.
pub(crate) const FIXTURE_PERIOD: &str = "rumoca_fixture_period";

/// Refine `block` and render `template` for `model`, with `sources` resolving
/// trace anchors and [`fixture_facts`] as the artifact facts.
pub(crate) fn render_refined(
    block: &CheckedAlgorithmBlock,
    sources: &rumoca_core::SourceMap,
    template: &str,
    model: &str,
) -> Result<String, String> {
    let (package, refined) = refine(block)?;
    AlgorithmCodeTemplateRenderer::with_solve_block(&package, &refined, sources)
        .and_then(|renderer| {
            renderer.render_with_name_and_artifact(template, model, &fixture_facts())
        })
        .map_err(|error| error.to_string())
}

/// Placeholder checksum-web facts: every field a packaging template reads (the
/// Production Code manifest), so one helper renders the C model units and the
/// manifest alike. The C templates read none of them.
pub(crate) fn fixture_facts() -> serde_json::Value {
    serde_json::json!({
        "identities": {"pc_manifest": "id", "ac_manifest": "id"},
        "checksums": {
            "ac_manifest_sha1": "0",
            "c_header_sha1": "0",
            "c_source_sha1": "0",
            "c_kernels_header_sha1": "0",
            "c_kernels_source_sha1": "0",
            "c_format_sha1": "0"
        },
        "generated_at": "1970-01-01T00:00:00Z",
        "generation_tool": "test"
    })
}

/// A fixture block's package and its refinement under the C targets'
/// binary32/signed32 profile.
pub(crate) fn refine(
    block: &CheckedAlgorithmBlock,
) -> Result<
    (
        AlgorithmCodePackage,
        rumoca_phase_solve::RefinedAlgorithmBlock,
    ),
    String,
> {
    let package = package(block)?;
    let profile = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary32,
        SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into())
            .expect("the signed32 domain is valid"),
    );
    let refined = rumoca_phase_solve::lower_algorithm_block(&package, profile)
        .map_err(|error| error.to_string())?;
    Ok((package, refined))
}

/// Use a scalar Real constant as the fixture clock, adding one if needed.
pub(crate) fn package(block: &CheckedAlgorithmBlock) -> Result<AlgorithmCodePackage, String> {
    let mut raw = block.block().clone();
    let clock = raw
        .protected
        .iter()
        .find(|entity| {
            entity.kind == galec::ProtectedKind::Constant
                && matches!(
                    entity.decl.ty,
                    galec::TypeRef::Primitive(galec::ScalarType::Real)
                )
                && entity.decl.dimensions.is_empty()
        })
        .map(|entity| entity.decl.name.lexeme().to_owned());
    let clock = clock.unwrap_or_else(|| {
        let mut decl = galec::VariableDeclaration::scalar(
            galec::ScalarType::Real,
            galec::Name::ident(FIXTURE_PERIOD),
        );
        decl.span = raw.span;
        raw.protected.push(galec::ProtectedEntity {
            kind: galec::ProtectedKind::Constant,
            decl,
            start: Some(galec::Expression::Real(0.01)),
        });
        raw.initialize_constants
            .statements
            .push(galec::Spanned::dummy(galec::Statement::Assignment {
                target: galec::Reference::state(galec::Name::ident(FIXTURE_PERIOD)),
                value: galec::Expression::Real(0.01),
            }));
        FIXTURE_PERIOD.to_owned()
    });
    complete_startup(&mut raw);
    fill_dummy_spans(&mut raw);
    let declarations = raw.interface.len() + raw.protected.len();
    AlgorithmCodePackage::construct(raw, vec![None; declarations], &clock)
        .map_err(|error| format!("fixture package: {error:?}"))
}

/// Solve operations carry provenance, so a hand-built fixture's empty spans
/// are filled: with the fixture's first real span when it has one (so a
/// traceability fixture's every anchor still resolves), else with distinct
/// synthetic spans. Real spans are kept.
fn fill_dummy_spans(block: &mut galec::Block) {
    let anchor = first_real_span(block);
    let source = rumoca_core::SourceId::from_source_name("fixture.alg");
    let mut next = 0usize;
    let mut fresh = |span: &mut rumoca_core::Span| {
        if *span == rumoca_core::Span::DUMMY {
            next += 1;
            *span =
                anchor.unwrap_or_else(|| rumoca_core::Span::from_offsets(source, next, next + 1));
        }
    };
    fresh(&mut block.span);
    for variable in &mut block.interface {
        fresh(&mut variable.decl.span);
    }
    for entity in &mut block.protected {
        fresh(&mut entity.decl.span);
    }
    for kind in galec::BlockMethodKind::ALL {
        let method = block.method_mut(kind);
        fresh(&mut method.span);
        for local in &mut method.locals {
            fresh(&mut local.span);
        }
        fill_statements(&mut method.statements, &mut fresh);
    }
    for function in block
        .protected_functions
        .iter_mut()
        .chain(&mut block.public_functions)
    {
        fresh(&mut function.span);
        for parameter in &mut function.parameters {
            fresh(&mut parameter.decl.span);
        }
        for local in &mut function.locals {
            fresh(&mut local.span);
        }
        fill_statements(&mut function.statements, &mut fresh);
    }
}

fn fill_statements(
    statements: &mut [galec::Spanned<galec::Statement>],
    fresh: &mut impl FnMut(&mut rumoca_core::Span),
) {
    for statement in statements {
        fresh(&mut statement.span);
        match &mut statement.node {
            galec::Statement::If(if_statement) => {
                for branch in &mut if_statement.branches {
                    fresh(&mut branch.span);
                    fill_statements(&mut branch.body, fresh);
                }
                if let Some(body) = &mut if_statement.else_body {
                    fill_statements(body, fresh);
                }
            }
            galec::Statement::For(for_loop) => fill_statements(&mut for_loop.body, fresh),
            _ => {}
        }
    }
}

/// A checked fixture already owns its initializers. Fill only the row-major
/// package metadata omitted by hand-written parser fixtures.
fn complete_startup(block: &mut galec::Block) {
    for variable in &mut block.interface {
        if variable.start.is_none() {
            variable.start = flat_zero(&variable.decl);
        }
    }
}

fn extents(decl: &galec::VariableDeclaration) -> Vec<usize> {
    decl.dimensions
        .iter()
        .filter_map(|dimension| match dimension {
            galec::Dimension::Expr(galec::Expression::Integer(extent)) => {
                usize::try_from(*extent).ok()
            }
            _ => None,
        })
        .collect()
}

fn zero(decl: &galec::VariableDeclaration) -> Option<galec::Expression> {
    let galec::TypeRef::Primitive(scalar) = &decl.ty else {
        return None;
    };
    let element = match scalar {
        galec::ScalarType::Real => galec::Expression::Real(0.0),
        galec::ScalarType::Integer => galec::Expression::Integer(0),
        galec::ScalarType::Boolean => galec::Expression::Bool(false),
    };
    Some(extents(decl).iter().rev().fold(element, |inner, extent| {
        galec::Expression::Array(vec![inner; *extent])
    }))
}

fn flat_zero(decl: &galec::VariableDeclaration) -> Option<galec::Expression> {
    let element = zero(&galec::VariableDeclaration {
        dimensions: Vec::new(),
        ..decl.clone()
    })?;
    let extents = extents(decl);
    Some(if extents.is_empty() {
        element
    } else {
        galec::Expression::Array(vec![element; extents.iter().product()])
    })
}

fn first_real_span(block: &galec::Block) -> Option<rumoca_core::Span> {
    fn in_statements(statements: &[galec::Spanned<galec::Statement>]) -> Option<rumoca_core::Span> {
        statements.iter().find_map(|statement| {
            if statement.span != rumoca_core::Span::DUMMY {
                return Some(statement.span);
            }
            match &statement.node {
                galec::Statement::If(if_statement) => if_statement
                    .branches
                    .iter()
                    .find_map(|branch| in_statements(&branch.body))
                    .or_else(|| if_statement.else_body.as_deref().and_then(in_statements)),
                galec::Statement::For(for_loop) => in_statements(&for_loop.body),
                _ => None,
            }
        })
    }
    galec::BlockMethodKind::ALL
        .map(|kind| block.method(kind))
        .into_iter()
        .find_map(|method| in_statements(&method.statements))
}

/// Hand-built tests specify only the sampling body. Give each fixture
/// shape-correct default initialization before crossing the checked boundary.
pub(crate) fn checked_fixture(
    mut block: galec::Block,
) -> Result<CheckedAlgorithmBlock, rumoca_ir_galec::package::PackageError> {
    for variable in &mut block.interface {
        variable.start = zero(&variable.decl);
    }
    for variable in &mut block.protected {
        variable.start = zero(&variable.decl);
    }
    block.initialize_from_starts();
    for variable in &mut block.interface {
        variable.start = flat_zero(&variable.decl);
    }
    for variable in &mut block.protected {
        variable.start = flat_zero(&variable.decl);
    }
    CheckedAlgorithmBlock::construct(block)
}
