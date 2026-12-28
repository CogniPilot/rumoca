//! MLS 3.7 §7.3: "A redeclare construct in a modifier replaces the declaration
//! of a local class or component with another declaration." The component
//! then has the new declaration's type, so a reference reaches a member only
//! that type has: `h(redeclare R2 r)` gives `h.r` the field `c` of `R2`,
//! which the replaced type `R1` does not have. A member only the replaced type
//! has is then refused, since the component no longer has it.

use rumoca::{Compiler, CompilerError};
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"package NewMembers
  record R1
    parameter Real a = 1;
    parameter Real b = 2;
  end R1;
  record R2
    extends R1;
    parameter Real c = 3;
  end R2;
  model RecHolder
    replaceable parameter R1 r;
  end RecHolder;
  record R0
    parameter Real a = 1;
  end R0;
  record Ra
    extends R0;
    parameter Real d = 4;
  end Ra;
  model WideHolder
    replaceable parameter R1 r constrainedby R0;
  end WideHolder;
  model NewOnly
    WideHolder h(redeclare Ra r);
    output Real out = h.r.d;
  end NewOnly;
  model OldOnly
    WideHolder h(redeclare Ra r);
    output Real out = h.r.b;
  end OldOnly;
  model Default
    RecHolder h(redeclare R2 r);
    output Real out = h.r.c;
  end Default;
  model Valued
    RecHolder h(redeclare R2 r = R2(a = 7, c = 8));
    output Real out = 10 * h.r.a + h.r.c;
  end Valued;
end NewMembers;
"#;

/// The value of `out` at the end of a short run of `NewMembers.<model>`.
fn out(model: &str) -> f64 {
    let compiled = Compiler::new()
        .model(&format!("NewMembers.{model}"))
        .compile_str(SOURCE, "NewMembers.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.01,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    let column = result
        .names
        .iter()
        .position(|name| name == "out")
        .unwrap_or_else(|| panic!("{model} records out: {:?}", result.names));
    *result.data[column].last().expect("a sample")
}

#[test]
fn a_redeclared_component_has_the_fields_of_its_new_type() {
    assert_eq!(out("Default"), 3.0, "h.r.c is R2's default");
}

#[test]
fn a_redeclared_component_s_value_sets_a_field_of_its_new_type() {
    assert_eq!(out("Valued"), 78.0, "a = 7 and c = 8 from R2(a = 7, c = 8)");
}

#[test]
fn a_member_only_the_new_type_has_is_reached_and_one_only_the_old_type_had_is_refused() {
    assert_eq!(out("NewOnly"), 4.0, "h.r.d is Ra's default");
    let Err(error) = Compiler::new()
        .model("NewMembers.OldOnly")
        .compile_str(SOURCE, "NewMembers.mo")
    else {
        panic!("h.r.b names a member only R1 had");
    };
    let CompilerError::CompileDiagnosticsError { failures, .. } = error else {
        panic!("expected the instantiation diagnostic, got {error:?}");
    };
    let messages: Vec<&str> = failures
        .iter()
        .map(|failure| failure.error.as_str())
        .collect();
    assert_eq!(
        messages,
        ["redeclaration error for `b`: selected redeclare class has no such member"],
        "the refusal names the member"
    );
}
