//! Read the integration catalogues through the compiler's evaluated parameter
//! layout. The generator never parses Modelica expressions or evaluates them.

mod embedded;

use std::collections::{BTreeMap, BTreeSet};

use rumoca_compile::{Session, codegen::SolveTemplateRenderer};
use rumoca_ir_solve as solve;

const MODEL: &str = "Rumoca.DifferentialEquations.FixedStepMethods";

#[derive(serde::Serialize, Debug)]
struct Tableau {
    name: String,
    symbol: String,
    order: u32,
    primary: bool,
    abscissae: Vec<f64>,
    rows: Vec<Vec<f64>>,
    weights: Vec<f64>,
}

#[derive(serde::Serialize)]
struct Method {
    #[serde(flatten)]
    tableau: Tableau,
    end_stage: Option<usize>,
    extension_order: u32,
}

#[derive(serde::Serialize)]
struct Catalogue {
    fixed_methods: Vec<Method>,
}

type Fields = BTreeMap<String, f64>;

fn declarations(model: &solve::SolveModel) -> BTreeMap<String, Fields> {
    let mut records = BTreeMap::new();
    for (path, slot) in model.problem.layout.scalar_bindings() {
        let Some((name, field)) = path.split_once('.') else {
            continue;
        };
        let value = match slot {
            solve::ScalarSlot::P { index, .. } => model.parameters.value(index).unwrap(),
            solve::ScalarSlot::Constant(value) => value,
            _ => panic!("{path} must be a constant method parameter"),
        };
        assert!(value.is_finite(), "non-finite method parameter {path}");
        let fields = records.entry(name.to_owned()).or_insert_with(Fields::new);
        assert!(
            fields.insert(field.to_owned(), value).is_none(),
            "duplicate {path}"
        );
    }
    records
}

fn value(name: &str, fields: &mut Fields, field: &str) -> f64 {
    fields
        .remove(field)
        .unwrap_or_else(|| panic!("missing {name}.{field}"))
}

fn integer(name: &str, fields: &mut Fields, field: &str) -> u32 {
    let number = value(name, fields, field);
    let result = number as u32;
    assert_eq!(
        f64::from(result),
        number,
        "invalid integer in {name}.{field}"
    );
    result
}

fn read_tableau(name: String, fields: &mut Fields) -> Tableau {
    let order = integer(&name, fields, "order");
    let n = integer(&name, fields, "stages") as usize;
    let mut take = |field: &str| value(&name, fields, field);
    let primary = match take("primary") {
        0.0 => false,
        1.0 => true,
        _ => panic!("invalid primary flag in {name}"),
    };
    assert!(order > 0 && n >= order as usize, "invalid order in {name}");
    let mut abscissae = Vec::new();
    let mut rows = Vec::new();
    let mut weights = Vec::new();
    for i in 1..=n {
        abscissae.push(take(&format!("c[{i}]")));
        weights.push(take(&format!("b[{i}]")));
        let mut row = Vec::new();
        for j in 1..=n {
            let coefficient = take(&format!("A[{i},{j}]"));
            if j < i {
                row.push(coefficient);
            } else {
                assert_eq!(coefficient, 0.0, "implicit entry {name}.A[{i},{j}]");
            }
        }
        rows.push(row);
    }
    assert_eq!(abscissae[0], 0.0, "first stage of {name}");
    assert!(
        name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_'),
        "method identifier {name}"
    );
    Tableau {
        symbol: name.to_ascii_uppercase(),
        name,
        order,
        primary,
        abscissae,
        rows,
        weights,
    }
}

fn read_method(name: String, mut fields: Fields) -> Method {
    let end_stage = (integer(&name, &mut fields, "endStage") as usize).checked_sub(1);
    let extension_order = integer(&name, &mut fields, "extensionOrder");
    let tableau = read_tableau(name, &mut fields);
    let name = &tableau.name;
    assert!(fields.is_empty(), "unexpected fields in {name}: {fields:?}");
    if let Some(stage) = end_stage {
        assert_eq!(
            tableau.abscissae.get(stage),
            Some(&1.0),
            "end stage of {name}"
        );
        assert!(
            (1..=tableau.order).contains(&extension_order),
            "extension order of {name}"
        );
    } else {
        assert_eq!(extension_order, 1, "chord of {name}");
    }
    Method {
        tableau,
        end_stage,
        extension_order,
    }
}

fn catalogue(records: BTreeMap<String, Fields>) -> Catalogue {
    assert!(!records.is_empty(), "missing method declarations");
    let mut defaults = BTreeSet::new();
    let mut symbols = BTreeSet::new();
    let mut fixed_methods = Vec::new();
    for (name, fields) in records {
        let method = read_method(name, fields);
        let table = &method.tableau;
        assert!(
            symbols.insert(table.symbol.clone()),
            "ambiguous method symbol {}",
            table.symbol
        );
        assert!(
            !table.primary || defaults.insert(table.order),
            "multiple defaults for order {}",
            table.order
        );
        fixed_methods.push(method);
    }
    Catalogue { fixed_methods }
}

pub(super) fn generate(compiler: &mut Session) -> String {
    render(compiler, MODEL, catalogue)
}

pub(super) fn generate_embedded(compiler: &mut Session) -> String {
    render(compiler, embedded::MODEL, embedded::catalogue)
}

fn render<T: serde::Serialize>(
    compiler: &mut Session,
    name: &str,
    build: impl FnOnce(BTreeMap<String, Fields>) -> T,
) -> String {
    let compiled = compiler
        .compile_model(name)
        .expect("compile method declarations");
    let model = rumoca_sim::lower_dae_for_simulation(&compiled.dae, &Default::default())
        .expect("lower method parameters");
    let methods = build(declarations(&model));
    let renderer =
        SolveTemplateRenderer::new_owned_model(model.into(), None).expect("prepare tableaus");
    let template = super::builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let source = renderer
        .render_with_name_and_artifact(template, name, &methods)
        .expect("print tableaus");
    format!(
        "// Generated from {name} by numerics_codegen.\n\n{}\n",
        source.trim()
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn records() -> BTreeMap<String, Fields> {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let compiled = super::super::session(&root).compile_model(MODEL).unwrap();
        declarations(
            &rumoca_sim::lower_dae_for_simulation(&compiled.dae, &Default::default()).unwrap(),
        )
    }

    #[test]
    fn a_new_declaration_requires_no_registration() {
        let mut entries = records();
        entries.insert("AnotherMethod".to_owned(), entries["Midpoint"].clone());
        let methods = catalogue(entries);
        assert!(
            methods
                .fixed_methods
                .iter()
                .any(|m| m.tableau.name == "AnotherMethod" && m.tableau.order == 2)
        );
    }

    #[test]
    #[should_panic(expected = "implicit entry")]
    fn diagonal_coefficients_cannot_be_silently_discarded() {
        let mut entries = records();
        entries
            .get_mut("Heun")
            .unwrap()
            .insert("A[2,2]".to_owned(), 1.0);
        catalogue(entries);
    }

    #[test]
    #[should_panic(expected = "multiple defaults")]
    fn order_selection_cannot_depend_on_declaration_order() {
        let mut entries = records();
        entries
            .get_mut("Midpoint")
            .unwrap()
            .insert("primary".to_owned(), 1.0);
        catalogue(entries);
    }
}
