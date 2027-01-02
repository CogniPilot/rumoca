//! MLS §§6.3–6.5, 7.3.2. Independently declared component types may match.
//! Every pair lacks a common base, so ancestry cannot decide either result.

use super::{FailedPhase, expect_failure_in_phase_with_code, expect_success};

fn check_pair(context: &str, required: &str, compatible: &str, incompatible: &str) {
    let source = |members: &str| {
        format!(
            "{context}
             block Required {required} end Required;
             model Candidate {members} end Candidate;
             model Holder replaceable Required slot; end Holder;
             model Test extends Holder(redeclare Candidate slot); end Test;"
        )
    };
    expect_success(&source(compatible), "Test");
    expect_failure_in_phase_with_code(
        &source(incompatible),
        "Test",
        FailedPhase::Instantiate,
        "EI027",
    );
}

#[test]
fn type_022_component_type_follows_only_fixed_aliases() {
    check_pair(
        "model Cell end Cell;
         model Selected model Fixed = Cell; replaceable model Slot = Cell; end Selected;
         model Alias = Selected.Fixed;
         model OpenAlias = Selected.Slot;",
        "Cell x;",
        "Alias x;",
        "OpenAlias x;",
    );
}

#[test]
fn type_027_conditions_refer_to_corresponding_members() {
    check_pair(
        "",
        "parameter Boolean has=true; Real y=1 if has;",
        "Real y=2 if has; parameter Boolean has=true;",
        "Real y=2 if not has; parameter Boolean has=true;",
    );
}

#[test]
fn type_029_enumeration_order_survives_independent_declarations() {
    check_pair(
        "type A=enumeration(lo,hi); type B=enumeration(lo,hi); type C=enumeration(hi,lo);",
        "A e=A.lo;",
        "B e=B.hi;",
        "C e=C.hi;",
    );
}

#[test]
fn type_023_fixed_component_requires_the_full_inheritance_interface() {
    check_pair(
        "model Inner protected Real x=1; end Inner;
         model Same protected Real x=2; end Same;
         model Changed Real x=2; end Changed;",
        "Inner p;",
        "Same p;",
        "Changed p;",
    );
    check_pair(
        "",
        "final parameter Real k=1;",
        "final parameter Real k=1;",
        "final parameter Real k=2;",
    );
}

#[test]
fn type_031_explicit_constraint_distinguishes_empty_from_missing_member() {
    let source = |required: &str| {
        format!(
            "model Required {required} end Required;
         model Candidate end Candidate;
         model Holder replaceable Required slot constrainedby Required; end Holder;
         model Test extends Holder(redeclare Candidate slot); end Test;"
        )
    };
    expect_success(&source(""), "Test");
    expect_failure_in_phase_with_code(
        &source("Real x=1;"),
        "Test",
        FailedPhase::Instantiate,
        "EI027",
    );
}
