//! Private printer test. The intentionally crossed pair cannot pass the public API.
use super::AlgorithmCodeTemplateRenderer;
use crate::codegen::solve_render_fixture_tests as support;
use crate::templates;
use rumoca_ir_galec::ast as galec;
mod fixture;
use fixture::{MODEL, paired_fixture, u_times_or_plus};

/// Render `template` from `package` and `refined` with every other input of
/// the paired control fixed: no source map, the fixture model name, fixed
/// artifact facts and the renderer's default options.
fn paired_render(
    package: &rumoca_ir_galec::package::AlgorithmCodePackage,
    refined: &rumoca_phase_solve::RefinedAlgorithmBlock,
    template: &str,
) -> String {
    let sources = rumoca_core::SourceMap::new();
    let view = crate::views::algorithm_code::AlgorithmCodeView::new(package, &sources).unwrap();
    AlgorithmCodeTemplateRenderer::solve_context(view, refined, &sources)
        .and_then(|renderer| {
            renderer.render_with_name_and_artifact(template, MODEL, &support::fixture_facts())
        })
        .expect("paired render")
}

/// Expression ownership, the paired-view control.
///
/// The input boundary held fixed for every render: the refined Solve block
/// (one value, refined once from the base), its binary32/signed32 profile,
/// the block name, interface declarations and spans (so the symbol policy
/// and state field map), the template bytes, the model name, the artifact
/// facts, the source map and the renderer's options. The only input that
/// varies is the GALEC package's DoStep right-hand side: a changed literal
/// and a changed operation. The C must not change; a body that re-read the
/// GALEC operations would.
#[test]
fn c_bodies_are_owned_by_the_solve_block_not_the_galec_expressions() {
    let base = paired_fixture(u_times_or_plus(galec::BinaryOp::Mul, 2.0));
    let (base_package, refined) = support::refine(&base).expect("base must refine");
    for (change, rhs) in [
        ("literal", u_times_or_plus(galec::BinaryOp::Mul, 3.0)),
        ("operation", u_times_or_plus(galec::BinaryOp::Add, 2.0)),
    ] {
        let variant = paired_fixture(rhs);
        let variant_package = support::package(&variant).expect("variant must package");
        // The change is real in the GALEC view…
        assert_ne!(
            format!("{base_package:?}"),
            format!("{variant_package:?}"),
            "the {change} change must reach the GALEC package"
        );
        // …and reaches the C when the Solve block carries it (sensitivity).
        let (_, variant_refined) = support::refine(&variant).expect("variant must refine");
        let model_c = templates::builtin_template_source("embedded-c-galec", "model.c.jinja")
            .expect("built-in template");
        assert_ne!(
            paired_render(&base_package, &refined, model_c),
            paired_render(&variant_package, &variant_refined, model_c),
            "the {change} change must show in C printed from its own refinement"
        );
        for (name, path) in [
            ("embedded-c-galec", "model.c.jinja"),
            ("embedded-c-galec", "model.h.jinja"),
            ("galec-production", "model.c.jinja"),
            ("galec-production", "model.h.jinja"),
            ("galec-production", "pc_manifest.xml.jinja"),
        ] {
            let template =
                templates::builtin_template_source(name, path).expect("built-in template");
            assert_eq!(
                paired_render(&base_package, &refined, template),
                paired_render(&variant_package, &refined, template),
                "{name}/{path}: with the Solve block fixed, a GALEC {change} change \
                 alone must not change the C"
            );
        }
    }
}
