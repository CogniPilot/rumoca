//! A record constructor call binding a `final` field.
//!
//! MLS 3.7 §12.6: a record component that does not allow a modification (a
//! `final` one) is not an input of the record's constructor, so `Fin(2, 20)`
//! over `record Fin Real a; final Real b = 1; Real c; end Fin` is `a = 2, c =
//! 20` with `b = 1`, and `Fin(a = 2, b = 9, c = 20)` is an error. This
//! compiler bound such calls over every component, giving `b = 20` or `b = 9`
//! silently. Until it binds them correctly they are refused (EI036 where a
//! component's binding is split into its fields, EF038 for a package
//! constant), and a call that gives only the other fields by name is read
//! correctly.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package Z
  record Fin
    Real a;
    final Real b = 1;
    Real c;
  end Fin;
  record Base0
    Real a;
    Real b = 5;
    Real c;
  end Base0;
  record FinX
    extends Base0(final b = 3);
  end FinX;
  package Datas
    constant Fin F = Fin(2, 20);
  end Datas;
  model Positional
    constant Fin f = Fin(2, 20);
    Real yb = f.b;
  end Positional;
  model FinalByModification
    constant FinX g = FinX(2, 20);
    Real yb = g.b;
  end FinalByModification;
  model NamesTheFinalField
    constant Fin f = Fin(a = 2, b = 9, c = 20);
    Real yb = f.b;
  end NamesTheFinalField;
  model PackageConstant
    Real yb = Datas.F.b;
  end PackageConstant;
  model OtherFieldsNamed
    constant Fin f = Fin(a = 2, c = 20);
    Real ya = f.a;
    Real yb = f.b;
    Real yc = f.c;
  end OtherFieldsNamed;
end Z;
"#;

fn refusal(model: &str) -> String {
    let Err(error) = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "final_fields.mo")
    else {
        panic!("{model}: the call binds a final field, so the model must be refused");
    };
    format!("{error:?}")
}

#[test]
fn a_constructor_call_binding_a_final_field_is_refused_not_read_wrong() {
    for (model, code, reason) in [
        (
            "Z.Positional",
            "EI036",
            "positional arguments are not bound while its field `b` is final",
        ),
        ("Z.FinalByModification", "EI036", "its field `b` is final"),
        (
            "Z.NamesTheFinalField",
            "EI036",
            "its field `b` is final, so it is not a constructor input",
        ),
        ("Z.PackageConstant", "EF038", "while its field `b` is final"),
    ] {
        let message = refusal(model);
        assert!(
            message.contains(code) && message.contains(reason),
            "{model}: {message}"
        );
    }
}

#[test]
fn a_constructor_call_naming_only_the_other_fields_keeps_the_final_binding() {
    let compiled = Compiler::new()
        .model("Z.OtherFieldsNamed")
        .compile_str(SOURCE, "final_fields.mo")
        .unwrap_or_else(|error| panic!("{error:#}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..Default::default()
        },
    )
    .unwrap_or_else(|error| panic!("{error}"));
    let value = |name: &str| {
        let column = result
            .names
            .iter()
            .position(|n| n == name)
            .unwrap_or_else(|| panic!("no {name} in {:?}", result.names));
        *result.data[column].last().expect("a sample")
    };
    assert_eq!([value("ya"), value("yb"), value("yc")], [2.0, 1.0, 20.0]);
}

/// MLS 3.7 §12.6: a record constructor takes one input per component, so a
/// call with more positional arguments than the record has components is an
/// error (EI037). The extra argument was dropped silently.
#[test]
fn a_constructor_call_with_more_positional_arguments_than_inputs_is_refused() {
    const SOURCE: &str = r#"
package P
  record Base0
    Real a;
    Real c;
  end Base0;
  model TooMany
    parameter Base0 b = Base0(1, 2, 3);
    Real y = b.a;
  end TooMany;
end P;
"#;
    let Err(error) = Compiler::new()
        .model("P.TooMany")
        .compile_str(SOURCE, "too_many.mo")
    else {
        panic!("three positional arguments for two inputs must be refused");
    };
    let message = format!("{error:?}");
    assert!(
        message.contains("EI037") && message.contains("3 positional arguments for 2 inputs"),
        "{message}"
    );
}

/// MLS 3.7 §12.4.1: each argument of a constructor call fills an input of its
/// own. OpenModelica refuses all four.
#[test]
fn a_constructor_call_filling_no_input_of_its_own_is_refused() {
    for (call, reason) in [
        ("R(1, a = 2)", "input `a` is given twice"),
        ("R(a = 1, a = 2)", "input `a` is given twice"),
        ("R(1, zz = 2)", "no input `zz`"),
        ("R(a = 1, b = 2, zz = 3)", "no input `zz`"),
    ] {
        let source = format!(
            "record R\n  Real a;\n  Real b = 7;\nend R;\nmodel W\n  R r = {call};\n  Real y = r.a;\nend W;\n"
        );
        let Err(error) = Compiler::new().model("W").compile_str(&source, "W.mo") else {
            panic!("{call} must be refused");
        };
        let message = format!("{error:?}");
        assert!(
            message.contains("EI037") && message.contains(reason),
            "{call}: {message}"
        );
    }
}
