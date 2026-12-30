//! Checked parameter records shared by the numerical catalogues.
use std::collections::BTreeMap;

use rumoca_compile::{Session, codegen::SolveTemplateRenderer};
use rumoca_ir_solve as solve;

pub(super) type Fields = BTreeMap<String, f64>;

#[derive(serde::Serialize)]
struct Projection {
    budgets: BTreeMap<&'static str, u32>,
    factors: Fields,
}

fn projection_settings(mut records: BTreeMap<String, Fields>) -> Projection {
    let mut factors = records.remove("projection").expect("projection settings");
    assert!(records.is_empty());
    let mut budgets = BTreeMap::new();
    for name in [
        "refreshIterations",
        "refinementIterations",
        "manifoldIterations",
        "trustIterations",
        "tearIterations",
        "backtracks",
    ] {
        let count = integer("projection", &mut factors, name);
        assert!((1..=i32::MAX as u32).contains(&count), "invalid {name}");
        budgets.insert(name, count);
    }
    assert_eq!(factors.len(), 7);
    assert!(factors["tolerance"] > 0.0);
    for name in [
        "trustFraction",
        "sufficientDecrease",
        "correctionFloor",
        "keepFraction",
    ] {
        assert!(
            factors[name] > 0.0 && factors[name] <= 1.0,
            "invalid {name}"
        );
    }
    assert!(factors["sufficientDecrease"] < 1.0);
    assert!(factors["improvement"] > 1.0 && factors["regularMultiple"] >= 1.0);
    Projection { budgets, factors }
}

pub(super) fn projection(compiler: &mut Session) -> String {
    render(
        compiler,
        "Rumoca.DifferentialEquations.Projection.Defaults",
        projection_settings,
    )
}

pub(super) fn declarations(model: &solve::SolveModel) -> BTreeMap<String, Fields> {
    let mut records = BTreeMap::new();
    for (path, slot) in model.problem.layout.scalar_bindings() {
        let Some((name, field)) = rumoca_core::split_first_top_level(&path) else {
            continue;
        };
        let value = match slot {
            solve::ScalarSlot::P { index, .. } => model.parameters.value(index).unwrap(),
            solve::ScalarSlot::Constant(value) => value,
            _ => panic!("{path} must be a constant numerical parameter"),
        };
        assert!(value.is_finite(), "non-finite numerical parameter {path}");
        let fields = records.entry(name.to_owned()).or_insert_with(Fields::new);
        assert!(
            fields.insert(field.to_owned(), value).is_none(),
            "duplicate {path}"
        );
    }
    records
}

pub(super) fn value(name: &str, fields: &mut Fields, field: &str) -> f64 {
    fields
        .remove(field)
        .unwrap_or_else(|| panic!("missing {name}.{field}"))
}

pub(super) fn integer(name: &str, fields: &mut Fields, field: &str) -> u32 {
    let number = value(name, fields, field);
    let result = number as u32;
    assert_eq!(
        f64::from(result),
        number,
        "invalid integer in {name}.{field}"
    );
    result
}

pub(super) fn render<T: serde::Serialize>(
    compiler: &mut Session,
    name: &str,
    build: impl FnOnce(BTreeMap<String, Fields>) -> T,
) -> String {
    let compiled = compiler
        .compile_model(name)
        .expect("compile numerical declarations");
    let model = rumoca_sim::lower_dae_for_simulation(&compiled.dae, &Default::default())
        .expect("lower numerical parameters");
    let artifact = build(declarations(&model));
    let renderer = SolveTemplateRenderer::new_owned_model(model.into(), None)
        .expect("prepare numerical parameters");
    let template = super::builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let source = renderer
        .render_with_name_and_artifact(template, name, &artifact)
        .expect("print numerical parameters");
    format!(
        "// Generated from {name} by numerics_codegen.\n\n{}\n",
        source.trim()
    )
}
