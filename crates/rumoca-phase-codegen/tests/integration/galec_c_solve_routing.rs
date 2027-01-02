//! #483: every GALEC C model unit prints from a Solve refinement.
//!
//! Two properties together make that a routing guarantee rather than a
//! convention each caller has to remember:
//!
//! * every built-in artifact template that prints GALEC C from the Solve view
//!   (it reads both the Algorithm Code and Solve views; the Production Code
//!   manifest does too, for the refined block's digest) belongs to a
//!   target whose manifest declares `ir = "algorithm-block"`, the IR every C
//!   entry point (CLI, LSP preview, both WASM bindings) refines before it
//!   renders; and
//! * those templates fail closed when rendered without a refinement, so a
//!   path that forgot to refine — including a custom manifest that inherits
//!   them under another IR — gets an error, never the pre-Solve C; and
//! * with both views present, the C bodies are owned by the Solve block: a
//!   change to the old GALEC method expressions alone leaves the C unchanged.

use rumoca_ir_galec::ast as galec;
use rumoca_ir_galec::package::CheckedAlgorithmBlock;
use rumoca_phase_codegen::{
    AlgorithmCodeTemplateRenderer, render_algorithm_code_template_with_artifact,
    render_checked_algorithm_block_template_with_artifact, templates,
};

use crate::support;

mod fixture;
use fixture::{MODEL, paired_fixture, u_times_or_plus};

/// Whether `source` reads both the Algorithm Code view and the Solve view: a
/// GALEC model unit printed from its refinement. (The ODE targets read a
/// `solve_block` of their own IR and no Algorithm Code view.)
fn reads_refined_galec(source: &str) -> bool {
    reads(source, "algorithm_code") && reads(source, "solve_block")
}

/// Whether `source` names `view`, directly or through a shared template it
/// extends, includes or imports (each followed once: partials import one
/// another).
fn reads(source: &str, view: &str) -> bool {
    let mut pending = vec![source];
    let mut seen = std::collections::BTreeSet::new();
    while let Some(source) = pending.pop() {
        if source.contains(view) {
            return true;
        }
        for name in shared_references(source) {
            if let Some(shared) = templates::shared_template(name).filter(|_| seen.insert(name)) {
                pending.push(shared.source);
            }
        }
    }
    false
}

/// The shared template names `source` pulls in.
fn shared_references(source: &str) -> Vec<&str> {
    let mut names = Vec::new();
    for keyword in ["extends \"", "include \"", "import \"", "from \""] {
        for (at, _) in source.match_indices(keyword) {
            names.extend(source[at + keyword.len()..].split('"').next());
        }
    }
    names
}

/// The built-in (target, artifact template) pairs that print a GALEC model
/// unit from its Solve refinement, in target then path order.
fn solve_c_artifacts() -> Vec<(&'static str, &'static str)> {
    templates::builtin_targets()
        .iter()
        .flat_map(|target| {
            target
                .templates
                .iter()
                .filter(|template| template.role == templates::BuiltinTemplateRole::Artifact)
                .filter(|template| reads_refined_galec(template.source))
                .map(|template| (target.name, template.path))
        })
        .collect::<std::collections::BTreeSet<_>>()
        .into_iter()
        .collect()
}

#[test]
fn every_template_that_prints_solve_c_belongs_to_an_algorithm_block_target() {
    let artifacts = solve_c_artifacts();
    // Positive control: both C targets' model units are found, so a scan that
    // matched nothing cannot pass vacuously.
    assert_eq!(
        artifacts,
        [
            ("embedded-c-galec", "model.c.jinja"),
            ("embedded-c-galec", "model.h.jinja"),
            ("galec-production", "model.c.jinja"),
            ("galec-production", "model.h.jinja"),
            ("galec-production", "pc_manifest.xml.jinja"),
        ],
        "the Solve-reading artifact templates changed; review their routing"
    );
    for (name, path) in artifacts {
        let target = templates::builtin_target(name).expect("built-in target");
        assert!(
            target
                .manifest
                .lines()
                .any(|line| line.trim() == r#"ir = "algorithm-block""#),
            "{name}/{path} reads the Solve view, so {name} must declare the \
             algorithm-block IR every C entry point refines for"
        );
    }
}

fn fixture() -> CheckedAlgorithmBlock {
    let mut block = galec::Block::new(galec::Name::ident(MODEL));
    block.interface = vec![galec::InterfaceVariable {
        kind: galec::InterfaceKind::Output,
        decl: galec::VariableDeclaration::scalar(galec::ScalarType::Real, galec::Name::ident("y")),
        start: None,
    }];
    block.do_step.statements = vec![galec::Spanned::new(
        galec::Statement::Assignment {
            target: galec::Reference::state(galec::Name::ident("y")),
            value: galec::Expression::Real(2.0),
        },
        rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name("r.mo"), 0, 1),
    )];
    support::checked_fixture(block).expect("routing fixture must be valid GALEC")
}

#[test]
fn the_solve_c_templates_render_only_from_a_refinement() {
    let block = fixture();
    let (package, _) = support::refine(&block).expect("routing fixture must refine");
    for (name, path) in solve_c_artifacts() {
        let template = templates::builtin_template_source(name, path).expect("built-in template");
        // Positive control: the refined route renders.
        support::render_refined(&block, &rumoca_core::SourceMap::new(), template, MODEL)
            .unwrap_or_else(|error| panic!("{name}/{path} must render when refined: {error}"));
        // The package route a non-algorithm-block manifest takes, and the
        // checked-block route of the unrefined `.alg` boundary, both refuse.
        // They get the same complete artifact facts, so only the missing
        // refinement can make them fail.
        let unrefined = [
            render_algorithm_code_template_with_artifact(
                &package,
                &support::fixture_facts(),
                template,
                MODEL,
            ),
            render_checked_algorithm_block_template_with_artifact(
                &block,
                &support::fixture_facts(),
                template,
                MODEL,
            ),
        ];
        for result in unrefined {
            assert!(
                result.is_err(),
                "{name}/{path} rendered without a Solve refinement:\n{}",
                result.unwrap_or_default()
            );
        }
    }
}

/// Render `template` from `package` and `refined` with every other input of
/// the paired control fixed: no source map, the fixture model name, fixed
/// artifact facts and the renderer's default options.
fn paired_render(
    package: &rumoca_ir_galec::package::AlgorithmCodePackage,
    refined: &rumoca_phase_solve::RefinedAlgorithmBlock,
    template: &str,
) -> String {
    AlgorithmCodeTemplateRenderer::with_solve_block(
        package,
        refined,
        &rumoca_core::SourceMap::new(),
    )
    .and_then(|renderer| {
        renderer.render_with_name_and_artifact(template, MODEL, &support::fixture_facts())
    })
    .expect("paired render")
}

/// The public boundary must reject a different GALEC operation or literal
/// before any rendering. The private printer control still checks identical
/// C for fixed Solve and changed source in algorithm_code_renderer.
#[test]
fn all_public_renderers_bind_the_checked_source_to_the_solve_root() {
    let base = paired_fixture(u_times_or_plus(galec::BinaryOp::Mul, 2.0));
    let (base_package, refined) = support::refine(&base).expect("base must refine");
    for (change, rhs) in [
        ("literal", u_times_or_plus(galec::BinaryOp::Mul, 3.0)),
        ("operation", u_times_or_plus(galec::BinaryOp::Add, 2.0)),
    ] {
        let variant = paired_fixture(rhs);
        let (variant_package, variant_refined) =
            support::refine(&variant).expect("variant must refine");
        // The change is real in the GALEC view…
        assert_ne!(
            format!("{base_package:?}"),
            format!("{variant_package:?}"),
            "the {change} change must reach the GALEC package"
        );
        // …and reaches the C when the Solve block carries it (sensitivity).
        let model_c = templates::builtin_template_source("embedded-c-galec", "model.c.jinja")
            .expect("built-in template");
        assert_ne!(
            paired_render(&base_package, &refined, model_c),
            paired_render(&variant_package, &variant_refined, model_c),
            "the {change} change must show in C printed from its own refinement"
        );
        let sources = rumoca_core::SourceMap::new();
        let mismatch =
            AlgorithmCodeTemplateRenderer::with_solve_block(&variant_package, &refined, &sources);
        assert!(mismatch.unwrap_err().to_string().contains("does not match"));
        // A clone retains its root, a rebuilt package has no such evidence.
        assert!(
            AlgorithmCodeTemplateRenderer::with_solve_block(
                &base_package.clone(),
                &refined,
                &sources,
            )
            .is_ok()
        );
        let facts = support::fixture_facts();
        assert!(
            AlgorithmCodeTemplateRenderer::with_solve_block_and_reference(
                &base_package,
                &variant_package,
                &refined,
                &sources
            )
            .is_err()
        );
        assert!(
            AlgorithmCodeTemplateRenderer::with_solve_block_and_reference(
                &base_package,
                &variant_package,
                &variant_refined,
                &sources
            )
            .is_err()
        );
        assert!(
            AlgorithmCodeTemplateRenderer::with_solve_block_and_reference(
                &base_package,
                &base_package,
                &refined,
                &sources
            )
            .is_ok()
        );
        assert!(
            rumoca_phase_codegen::SolveBlockTemplateRenderer::new(
                &variant_package,
                &refined,
                &sources
            )
            .is_err()
        );
        for (name, path) in solve_c_artifacts() {
            let template = templates::builtin_template_source(name, path).unwrap();
            let render = |root| {
                rumoca_phase_codegen::render_checked_algorithm_block_template_with_solve(
                    variant_package.checked_block(),
                    root,
                    &sources,
                    &facts,
                    template,
                    MODEL,
                )
            };
            assert!(
                render(&refined).is_err(),
                "{change} must be refused for {name}/{path}"
            );
            assert!(render(&variant_refined).is_ok(), "{name}/{path}");
        }
    }
}

#[test]
fn a_wider_executable_cannot_be_paired_with_a_shorter_header_or_reference() {
    let vector = |n: usize| {
        let mut block = galec::Block::new(galec::Name::ident(MODEL));
        let mut decl =
            galec::VariableDeclaration::scalar(galec::ScalarType::Real, galec::Name::ident("y"));
        decl.dimensions = vec![galec::Dimension::Expr(galec::Expression::Integer(n as i64))];
        block.interface.push(galec::InterfaceVariable {
            kind: galec::InterfaceKind::Output,
            decl,
            start: None,
        });
        block.do_step.statements.push(galec::Spanned::new(
            galec::Statement::Assignment {
                target: galec::Reference::state(galec::Name::ident("y")),
                value: galec::Expression::Array(vec![galec::Expression::Real(2.0); n]),
            },
            rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name("r.mo"), 0, 1),
        ));
        support::checked_fixture(block).unwrap()
    };
    let (short, _) = support::refine(&vector(1)).unwrap();
    let (long, executable) = support::refine(&vector(2)).unwrap();
    let sources = rumoca_core::SourceMap::new();
    assert!(
        AlgorithmCodeTemplateRenderer::with_solve_block(&short, &executable, &sources).is_err()
    );
    assert!(AlgorithmCodeTemplateRenderer::with_solve_block(&long, &executable, &sources).is_ok());
}
