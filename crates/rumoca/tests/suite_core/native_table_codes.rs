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

/// Like the friction and gear parameters in MSL, read a table before the
/// simulation starts. The wrapper's name is independent of the C symbol.
fn parameter_lookup(source: &str) -> Result<Vec<f64>, rumoca_eval_dae::NumericEvaluationError> {
    let compiled = Compiler::new()
        .model("P.M")
        .compile_str(source, "table_parameter.mo")
        .expect("the table constructor binds the handle");
    compiled.dae.inspect(|view| {
        let (id, _) = view
            .variables()
            .find(|(_, variable)| variable.name().as_str() == "initialReading")
            .unwrap();
        rumoca_eval_dae::NumericEvaluator::new(view).initial_value(id)
    })
}

fn lookup_source() -> String {
    table_model(ORDINALS, "1", "2")
        .replace("function value", "pure function value")
        .replace(
            "[0, 0; 1, 1; 2, 4; 3, 9], {2}",
            "[0, 1, 20; 1, 3, 30], {3, 2}",
        )
        .replace(
            "Real y = value(t, 1, time);",
            "final parameter Real initialReading = value(t, 1, 0.25);
             Real y = initialReading + value(t, 2, time);",
        )
}

#[test]
fn a_parameter_lookup_uses_the_selected_column_and_interpolation() {
    let model = lookup_source();
    assert_eq!(parameter_lookup(&model).unwrap(), [22.5]);
    let single = model.replace("[0, 1, 20; 1, 3, 30]", "[0, 1, 20]");
    assert_eq!(parameter_lookup(&single).unwrap(), [20.0]);
}

#[test]
fn a_parameter_lookup_rejects_a_bad_column_and_a_different_abi() {
    let model = lookup_source();
    let bad_column = model.replace("t, 1, 0.25", "t, 3, 0.25");
    let fault = parameter_lookup(&bad_column).unwrap_err();
    assert!(
        fault
            .to_string()
            .contains("invalid external table column 3"),
        "{fault}"
    );
    let reordered = model.replace("getValue(handle, column, u)", "getValue(column, handle, u)");
    let fault = parameter_lookup(&reordered).unwrap_err();
    assert_eq!(
        fault.kind(),
        rumoca_eval_dae::NumericEvaluationErrorKind::ExternalFunction
    );
}

fn lookup_alias_derivatives(arguments: &str, slope_arguments: &str) -> usize {
    let model = table_model(ORDINALS, "2", "2")
        .replace("function value", "pure function value")
        .replace(
            "  end value;",
            &format!(
                r#"
    annotation(derivative=slope);
  end value;
  pure function slope
    input Table handle;
    input Integer column;
    input Real u;
    input Real du;
    output Real dy;
    external "C" dy = ModelicaStandardTables_CombiTable1D_getDerValue({slope_arguments});
  end slope;
  pure function aliasLookup
    input Table handle;
    input Integer column;
    input Real u;
    output Real y;
    external "C" y = ModelicaStandardTables_CombiTable1D_getValue({arguments});
  end aliasLookup;"#
            ),
        )
        .replace(
            "Real y = value(t, 1, time);",
            "parameter Boolean choose = true;
             Real y = if choose then value(t, 1, time) else aliasLookup(t, 1, time);",
        );
    let compiled = Compiler::new()
        .model("P.M")
        .compile_str(&model, "table_alias.mo")
        .expect("native interpolation interfaces");
    compiled.dae.inspect(|view| {
        (0..view.function_count())
            .filter_map(|index| view.function_id(index).and_then(|id| view.function(id)))
            .find(|function| function.name().as_str().ends_with("aliasLookup"))
            .expect("the mode is tunable")
            .derivatives()
            .len()
    })
}

#[test]
fn only_matching_native_interpolation_interfaces_share_a_first_derivative() {
    let slope = "handle, column, u, du";
    assert_eq!(lookup_alias_derivatives("handle, column, u", slope), 1);
    assert_eq!(lookup_alias_derivatives("column, handle, u", slope), 0);
    assert_eq!(
        lookup_alias_derivatives("handle, column, u", "handle, column, du, u"),
        0
    );
}

/// The native lookup reads the time, and the event scheduler reads the
/// cursors. Force both roles through an initial equation and a later knot.
fn timed_mode(abscissa: &str) -> Result<rumoca_sim::SimResult, String> {
    let source = table_model(ORDINALS, "3", "1")
        .replace("CombiTable1D", "CombiTimeTable")
        .replace("function value", "pure function value")
        .replace(
            "input Real u;",
            "input Real u; input Real next; input Real previous;",
        )
        .replace(
            "getValue(handle, column, u)",
            "getValue(handle, column, u, next, previous)",
        )
        .replace(
            "  model M",
            r#"
  pure function knot
    input Table handle;
    input Real u;
    output Real next;
    external "C" next = ModelicaStandardTables_CombiTimeTable_nextTimeEvent(handle, u);
  end knot;
  model M"#,
        )
        .replace(
            "Real y = value(t, 1, time);",
            &format!(
                r#"
    type Mode = enumeration(Low, High);
    Mode mode(fixed = false);
    discrete Real cursor(start=0, fixed=true);
    Real y = value(t, 1, {abscissa}, cursor, pre(cursor));
    Real x(start=0, fixed=true);
  initial equation
    mode = if y < 0.5 then Mode.Low else Mode.High;
  equation
    der(x) = if mode == Mode.Low then 1 else -1;
    when {{initial(), time >= pre(cursor)}} then
      cursor = knot(t, time);
    end when;
    when time >= 1.5 then
      mode = Mode.High;
    end when;"#
            ),
        );
    let model = Compiler::new()
        .model("P.M")
        .compile_str(&source, "timed_mode.mo")
        .expect("a well-typed time table");
    rumoca_sim::simulate_dae_with_diagnostics(
        &model.dae,
        &rumoca_sim::SimOptions {
            t_end: 1.25,
            dt: Some(0.125),
            ..Default::default()
        },
    )
    .map_err(|error| format!("{error:?}"))
}

#[test]
fn a_table_initializes_a_mode_independently_of_its_event_cursor() {
    let result = timed_mode("time").expect("the initial abscissa is known");
    let column = |name: &str| &result.data[result.names.iter().position(|n| n == name).unwrap()];
    assert_eq!(column("y")[0], 0.0);
    assert_eq!(column("y").last(), Some(&1.0));
    assert_eq!(column("mode")[0], 1.0);
    assert!((column("x").last().unwrap() - 1.25).abs() < 1e-8);
}

#[test]
fn a_cursor_used_as_the_abscissa_remains_an_initialization_dependency() {
    let error = timed_mode("cursor").expect_err("a held discrete input is not settled");
    assert!(
        error.contains("not proven independent of discrete values"),
        "{error}"
    );
}
