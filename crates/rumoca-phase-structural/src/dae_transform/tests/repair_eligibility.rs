//! Which prepared rows a hidden-dependence repair may stand on: an unchanged
//! source owner of the model itself, never a row a structural transform made.
//! Termination of both repair loops rests on this.

use super::equalities::independent_holonomic_model;
use super::*;
use dae::{DaeGeneration as G, DaeProvenance};

#[test]
fn a_transform_made_row_is_never_a_repair_support() {
    let model = independent_holonomic_model();
    let span = model.inspect(|view| match view.continuous_owners().next() {
        Some(dae::ContinuousOwnerView::Residual { equation, .. }) => equation.provenance().span(),
        _ => panic!("the fixture's first owner is a residual row"),
    });
    let source = DaeProvenance::source(span).expect("a source-backed span");
    let made =
        |generation| DaeProvenance::generated(generation, span).expect("a source-backed span");
    let eligible = lc_repair::unchanged_source_owner;
    assert!(eligible(source, source), "an unchanged written row");
    assert!(
        eligible(made(G::ConnectionEquation), made(G::ConnectionEquation)),
        "an unchanged row flattening made"
    );
    assert!(
        !eligible(made(G::IndexReduction), made(G::IndexReduction)),
        "a differentiated or repair-placed row"
    );
    assert!(
        !eligible(made(G::AliasElimination), made(G::AliasElimination)),
        "an alias-eliminated row"
    );
    assert!(
        !eligible(made(G::IndexReduction), source),
        "a prepared row that is not the source owner unchanged"
    );
}
