//! Validate embedded explicit pairs before issuing Co-Simulation step plans.

use super::{BTreeMap, BTreeSet, Fields, Tableau, integer, read_tableau, value};

pub(super) const MODEL: &str = "Rumoca.DifferentialEquations.EmbeddedMethods.Catalogue";

#[derive(serde::Serialize)]
struct Pair {
    table: Tableau,
    exponent: f64,
    safety: f64,
    min_factor: f64,
    max_factor: f64,
    tolerance: f64,
    max_substeps: u32,
}

#[derive(serde::Serialize)]
pub(super) struct Catalogue {
    embedded_methods: Vec<Pair>,
}

fn read_pair(name: String, mut fields: Fields) -> Pair {
    let mut table = read_tableau(name, &mut fields);
    let name = &table.name;
    assert!(table.order >= 2, "embedded order of {name}");
    // The host evaluates the start derivative. Export only subsequent stages.
    table.rows.remove(0);
    table.abscissae.remove(0);
    let max_substeps = integer(name, &mut fields, "maxSubsteps");
    let mut take = |field: &str| value(name, &mut fields, field);
    let exponent = take("exponent");
    let safety = take("safetyFactor");
    let min_factor = take("minFactor");
    let max_factor = take("maxFactor");
    let tolerance = take("defaultTolerance");
    assert!(fields.is_empty(), "unexpected fields in {name}: {fields:?}");
    assert!(
        exponent < 0.0 && safety > 0.0 && safety < 1.0,
        "controller of {name}"
    );
    assert!(
        min_factor > 0.0 && min_factor < 1.0 && max_factor >= 1.0,
        "step factors of {name}"
    );
    assert!(max_substeps > 0 && tolerance > 0.0, "step limits of {name}");
    Pair {
        table,
        exponent,
        safety,
        min_factor,
        max_factor,
        tolerance,
        max_substeps,
    }
}

pub(super) fn catalogue(records: BTreeMap<String, Fields>) -> Catalogue {
    let mut symbols = BTreeSet::from([String::from("HEUN")]);
    let mut embedded_methods = Vec::new();
    for (name, fields) in records {
        let method = read_pair(name, fields);
        assert!(
            symbols.insert(method.table.symbol.clone()),
            "ambiguous method symbol {}",
            method.table.name
        );
        embedded_methods.push(method);
    }
    assert_eq!(
        embedded_methods
            .iter()
            .filter(|pair| pair.table.primary)
            .count(),
        1,
        "one default adaptive method required"
    );
    embedded_methods.sort_by_key(|pair| !pair.table.primary);
    Catalogue { embedded_methods }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn records() -> BTreeMap<String, Fields> {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let compiled = super::super::super::session(&root)
            .compile_model(MODEL)
            .unwrap();
        let model =
            rumoca_sim::lower_dae_for_simulation(&compiled.dae, &Default::default()).unwrap();
        super::super::declarations(&model)
    }

    #[test]
    fn new_pair_includes_its_controller_and_only_post_start_stages() {
        let mut declarations = records();
        let mut extra = declarations["BogackiShampine32"].clone();
        extra.insert("safetyFactor".into(), 0.75);
        declarations.insert("AnotherPair".into(), extra);
        let methods = catalogue(declarations);
        let added = methods
            .embedded_methods
            .iter()
            .find(|p| p.table.name == "AnotherPair")
            .unwrap();
        assert_eq!(added.safety, 0.75);
        assert_eq!(added.table.abscissae, [0.5, 0.75, 1.0]);
        assert_eq!(added.table.rows[0], [0.5]);
        assert_eq!(added.table.weights.len(), 4);
    }

    #[test]
    #[should_panic(expected = "one default adaptive method")]
    fn ambiguous_adaptive_default_is_rejected() {
        let mut declarations = records();
        declarations
            .get_mut("BogackiShampine32")
            .unwrap()
            .insert("primary".into(), 1.0);
        catalogue(declarations);
    }

    #[test]
    #[should_panic(expected = "step factors")]
    fn rejected_trials_must_be_able_to_shrink() {
        let mut declarations = records();
        declarations
            .get_mut("DormandPrince54")
            .unwrap()
            .insert("minFactor".into(), 1.0);
        catalogue(declarations);
    }
}
