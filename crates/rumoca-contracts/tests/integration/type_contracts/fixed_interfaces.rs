//! MLS §§6.3.2 and 6.4. Sibling replacements still have to satisfy the
//! inheritance interface of a fixed component inside the public interface.

use super::{FailedPhase, expect_failure_in_phase_with_code, expect_success};

fn model(definitions: &str, required: &str, candidate: &str) -> String {
    format!(
        "{definitions}
         model Common end Common;
         model Required extends Common; {required} end Required;
         model Candidate extends Common; {candidate} end Candidate;
         model Holder replaceable Required slot; end Holder;
         model Test extends Holder(redeclare Candidate slot); end Test;"
    )
}

fn rejects(source: &str) {
    expect_failure_in_phase_with_code(source, "Test", FailedPhase::Instantiate, "EI027");
}

#[test]
fn fixed_component_preserves_protected_name_and_visibility() {
    let definitions = "model I protected Real x=1; end I;
                       model Same protected Real x=2; end Same;
                       model Missing end Missing;
                       model Public Real x=2; end Public;";
    expect_success(&model(definitions, "I p;", "Same p;"), "Test");
    rejects(&model(definitions, "I p;", "Missing p;"));
    rejects(&model(definitions, "I p;", "Public p;"));
    rejects(&model(definitions, "Public p;", "I p;"));
}

#[test]
fn inherited_protected_final_binding_is_checked_after_modification() {
    let definitions = "model Data parameter Real k=0; end Data;
                       model I protected extends Data(final k=1); end I;
                       model Same protected extends Data(final k=1); end Same;
                       model Changed protected extends Data(final k=2); end Changed;
                       model Mutable protected extends Data(k=1); end Mutable;";
    expect_success(&model(definitions, "I p;", "Same p;"), "Test");
    rejects(&model(definitions, "I p;", "Changed p;"));
    rejects(&model(definitions, "I p;", "Mutable p;"));
}

#[test]
fn public_and_fixed_occurrences_of_one_pair_are_distinct_obligations() {
    let definitions = "model Contract end Contract;
                       model I extends Contract; protected Real x=1; end I;
                       model K extends Contract; end K;";
    let left = "replaceable I openSlot constrainedby Contract;";
    let right = "replaceable K openSlot constrainedby Contract;";
    expect_success(&model(definitions, left, right), "Test");
    rejects(&model(
        definitions,
        &format!("I fixedSlot; {left}"),
        &format!("K fixedSlot; {right}"),
    ));
    rejects(&model(
        definitions,
        &format!("{left} I fixedSlot;"),
        &format!("{right} K fixedSlot;"),
    ));
}

#[test]
fn fixed_member_uses_the_resolved_exposure_through_short_aliases() {
    // Both routes terminate at Q.I. Only the route through P.F is fixed.
    let definitions = "model Cell Real x=1; end Cell;
                       model Q model I=Cell; end Q;
                       model P model F=Q; replaceable model R=Q; end P;
                       model Fixed=P.F.I; model Open=P.R.I;";
    for required in ["Cell p;", "Q.I p;"] {
        expect_success(&model(definitions, required, "P.F.I p;"), "Test");
        expect_success(&model(definitions, required, "Fixed p;"), "Test");
        rejects(&model(definitions, required, "P.R.I p;"));
        rejects(&model(definitions, required, "Open p;"));
    }
}

#[test]
fn qualified_requirement_stays_linked_to_its_replaceable_prefix() {
    let definitions = "model Cell Real x=1; end Cell;
                       model Q model I=Cell; end Q;
                       model P replaceable model R=Q; replaceable model T=Q;
                         replaceable model S=Cell; end P;
                       model Open=P.R.I;";
    for required in ["P.R.I p;", "Open p;"] {
        expect_success(&model(definitions, required, "P.R.I p;"), "Test");
        expect_success(&model(definitions, required, "Open p;"), "Test");
        rejects(&model(definitions, required, "P.S p;"));
        rejects(&model(definitions, required, "P.T.I p;"));
        rejects(&model(definitions, required, "Cell p;"));
    }
}

#[test]
fn nested_links_survive_an_equivalent_short_definition() {
    let definitions = "model Cell Real x=1; end Cell;
                       model Q model I=Cell; end Q;
                       model U replaceable model S=Q; end U;
                       model P replaceable model R=U; replaceable model T=U; end P;
                       model Open=P.R.S.I;";
    expect_success(&model(definitions, "P.R.S.I p;", "Open p;"), "Test");
    rejects(&model(definitions, "P.R.S.I p;", "P.T.S.I p;"));
}
