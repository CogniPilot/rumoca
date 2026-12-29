//! Read the integration catalogues through the compiler's evaluated parameter
//! layout. The generator never parses Modelica expressions or evaluates them.

mod embedded;

use std::collections::{BTreeMap, BTreeSet};

use rumoca_compile::Session;

#[cfg(test)]
use super::parameters::declarations;
use super::parameters::{Fields, integer, render, value};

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
