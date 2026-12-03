//! A native table is built only with an interpolation and an extrapolation the
//! table runtime carries out; any other value is refused by name, whether it
//! reaches the table as an enumeration literal or as an ordinal.

use rumoca::Compiler;

const SMOOTHNESS: [&str; 6] = [
    "LinearSegments",
    "ContinuousDerivative",
    "ConstantSegments",
    "MonotoneContinuousDerivative1",
    "MonotoneContinuousDerivative2",
    "ModifiedContinuousDerivative",
];
const EXTRAPOLATION: [&str; 4] = [
    "HoldLastPoint",
    "LastTwoPoints",
    "Periodic",
    "NoExtrapolation",
];

/// A model over a table handle bound to the standard table runtime, whose
/// constructor takes the two codes as `kind` and is called with `smoothness`
/// and `extrapolation`.
fn table_model(kind: [&str; 2], smoothness: &str, extrapolation: &str) -> String {
    let [smoothness_type, extrapolation_type] = kind;
    format!(
        r#"
package P
  type Smoothness = enumeration({});
  type Extrapolation = enumeration({});
  class Table
    extends ExternalObject;
    function constructor
      input String tableName;
      input String fileName;
      input Real table[:, :];
      input Integer columns[:];
      input {smoothness_type} smoothness;
      input {extrapolation_type} extrapolation;
      output Table handle;
      external "C" handle = ModelicaStandardTables_CombiTable1D_init3(
        fileName, tableName, table, size(table, 1), size(table, 2), columns,
        size(columns, 1), smoothness, extrapolation);
    end constructor;
    function destructor
      input Table handle;
      external "C" ModelicaStandardTables_CombiTable1D_close(handle);
    end destructor;
  end Table;
  function value
    input Table handle;
    input Integer column;
    input Real u;
    output Real y;
    external "C" y = ModelicaStandardTables_CombiTable1D_getValue(handle, column, u);
  end value;
  model M
    parameter Table t = Table("NoName", "NoName",
      [0, 0; 1, 1; 2, 4; 3, 9], {{2}}, {smoothness}, {extrapolation});
    Real y = value(t, 1, time);
  end M;
end P;
"#,
        SMOOTHNESS.join(", "),
        EXTRAPOLATION.join(", "),
    )
}

fn compile(kind: [&str; 2], smoothness: &str, extrapolation: &str) -> Result<(), String> {
    Compiler::new()
        .model("P.M")
        .compile_str(
            &table_model(kind, smoothness, extrapolation),
            "native_table_codes.mo",
        )
        .map(drop)
        .map_err(|error| format!("{error:?}"))
}

const LITERALS: [&str; 2] = ["Smoothness", "Extrapolation"];
const ORDINALS: [&str; 2] = ["Integer", "Integer"];

#[test]
fn a_table_accepts_the_interpolations_and_extrapolations_the_runtime_has() {
    for (index, smoothness) in SMOOTHNESS.iter().enumerate().take(3) {
        for (other, extrapolation) in EXTRAPOLATION.iter().enumerate().take(3) {
            let literal = compile(
                LITERALS,
                &format!("Smoothness.{smoothness}"),
                &format!("Extrapolation.{extrapolation}"),
            );
            assert_eq!(literal, Ok(()), "{smoothness} {extrapolation}");
            let (smoothness, extrapolation) = (index + 1, other + 1);
            let ordinal = compile(
                ORDINALS,
                &smoothness.to_string(),
                &extrapolation.to_string(),
            );
            assert_eq!(ordinal, Ok(()), "{smoothness} {extrapolation}");
        }
    }
}

/// Codes 4 to 6 were accepted and interpolated linearly.
#[test]
fn a_table_refuses_an_interpolation_the_runtime_does_not_have() {
    for smoothness in &SMOOTHNESS[3..] {
        let refused = compile(
            LITERALS,
            &format!("Smoothness.{smoothness}"),
            "Extrapolation.HoldLastPoint",
        )
        .expect_err(smoothness);
        assert!(
            refused.contains("`smoothness`") && refused.contains(smoothness),
            "{refused}"
        );
    }
    for code in [0, 4, 5, 6, 7] {
        let refused = compile(ORDINALS, &code.to_string(), "1").expect_err("an unsupported code");
        assert!(
            refused.contains(&format!("`smoothness` value `{code}`")),
            "{refused}"
        );
    }
}

/// NoExtrapolation (code 4) was accepted and held the last point, where MSL
/// stops with an error outside the table.
#[test]
fn a_table_refuses_an_extrapolation_the_runtime_does_not_have() {
    let refused = compile(
        LITERALS,
        "Smoothness.LinearSegments",
        "Extrapolation.NoExtrapolation",
    )
    .expect_err("NoExtrapolation");
    assert!(
        refused.contains("`extrapolation`") && refused.contains("NoExtrapolation"),
        "{refused}"
    );
    for code in [0, 4, 5] {
        let refused = compile(ORDINALS, "1", &code.to_string()).expect_err("an unsupported code");
        assert!(
            refused.contains(&format!("`extrapolation` value `{code}`")),
            "{refused}"
        );
    }
}
