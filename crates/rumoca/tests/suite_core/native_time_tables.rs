//! Native time tables with a stand-alone external object. No library is loaded.

use rumoca_eval_solve::model_wire::{deserialize_solve_model, solve_model_wire};
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

fn source(table: &str, model: &str) -> String {
    format!(
        r#"
package Test
  class Timed
    extends ExternalObject;
    impure function constructor
      input Real table[:, :];
      input Real startTime;
      input Integer columns[:];
      input Integer smoothness;
      input Integer extrapolation;
      input Real shiftTime = 0;
      output Timed handle;
      external "C" handle = ModelicaStandardTables_CombiTimeTable_init3(
        "NoName", "NoName", table, size(table, 1), size(table, 2), startTime,
        columns, size(columns, 1), smoothness, extrapolation, shiftTime, 1, false, ",", 0);
    end constructor;
    impure function destructor
      input Timed handle;
      external "C" ModelicaStandardTables_CombiTimeTable_close(handle);
    end destructor;
  end Timed;
  pure function readValue
    input Timed handle;
    input Integer column;
    input Real t;
    input Real nextEvent;
    input Real previousEvent;
    output Real y;
    external "C" y = ModelicaStandardTables_CombiTimeTable_getValue(
      handle, column, t, nextEvent, previousEvent);
  end readValue;
  pure function nextEvent
    input Timed handle;
    input Real t;
    output Real y;
    external "C" y = ModelicaStandardTables_CombiTimeTable_nextTimeEvent(handle, t);
  end nextEvent;
  model Probe
    parameter Timed handle = Timed({table});
    {model}
  end Probe;
end Test;
"#,
    )
}

fn compile(source: &str) -> rumoca::CompilationResult {
    rumoca::Compiler::new()
        .model("Test.Probe")
        .compile_str(source, "native_time_tables.mo")
        .expect("the native time table constructor binds its handle")
}

pub(super) fn compile_table(table: &str, model: &str) -> rumoca::CompilationResult {
    compile(&source(table, model))
}

fn simulate(table: &str, model: &str) -> SimResult {
    let compiled = compile_table(table, model);
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 3.0,
            dt: Some(0.25),
            ..SimOptions::default()
        },
    )
    .expect("the native time table simulates")
}

fn sample(sim: &SimResult, name: &str, time: f64) -> f64 {
    let column = sim.names.iter().position(|v| v == name).expect(name);
    let index = sim.times.iter().rposition(|&t| t == time).expect("sample");
    sim.data[column][index]
}

const SCHEDULED: &str = "
    discrete Real next(start = 0, fixed = true);
    Real u = readValue(handle, 1, time, next, pre(next));
    Boolean y = u >= 0.5;
  equation
    when {time >= pre(next), initial()} then
      next = nextEvent(handle, time);
    end when;";

#[test]
fn initial_relation_sees_the_right_limit_at_the_first_knot() {
    let sim = simulate("[0, 0; 0, 1; 1, 0], 0, {2}, 3, 1, 0", SCHEDULED);
    for (t, expected) in [(0.0, 1.0), (0.25, 1.0), (0.75, 1.0), (1.0, 0.0)] {
        assert_eq!(sample(&sim, "u", t), expected, "value at {t}");
        assert_eq!(sample(&sim, "y", t), expected, "relation at {t}");
    }
}

#[test]
fn final_jump_persists_past_the_last_knot() {
    let sim = simulate("[0, 1; 1, 1; 1, 0], 0, {2}, 1, 1", SCHEDULED);
    for (t, expected) in [(0.75, 1.0), (1.0, 0.0), (1.25, 0.0), (3.0, 0.0)] {
        assert_eq!(sample(&sim, "u", t), expected, "value at {t}");
    }
}

#[test]
fn start_gates_absolute_time_and_shift_offsets_the_interpolation() {
    let sim = simulate(
        "[0, 0; 1, 1; 3, 3], 0.5, {2}, 1, 1, 1",
        "Real y = readValue(handle, 1, time, 10, 10);",
    );
    for (t, expected) in [(0.25, 0.0), (0.5, 0.0), (1.5, 0.5), (2.0, 1.0)] {
        assert_eq!(sample(&sim, "y", t), expected, "value at {t}");
    }
}

#[test]
fn the_event_clock_starts_at_activation_then_follows_shifted_knots() {
    let sim = simulate("[0, 3; 1, 4; 3, 5], 0.5, {2}, 1, 1, 1", SCHEDULED);
    for (time, value, next) in [
        (0.25, 0.0, 0.5),
        (0.5, 3.0, 1.0),
        (1.5, 3.5, 2.0),
        (2.25, 4.125, 4.0),
    ] {
        assert_eq!(sample(&sim, "u", time), value, "value at {time}");
        assert_eq!(sample(&sim, "next", time), next, "event at {time}");
    }
}

#[test]
fn both_wires_retain_the_clock_of_a_shifted_time_table() {
    let compiled = compile_table(
        "[0, 3; 1, 4; 3, 5], 0.5, {2}, 1, 1, -0.25",
        "Real y = readValue(handle, 1, time, 10, 10);",
    );
    let axis = rumoca_core::TableAxis::Time {
        start: 0.5,
        shift: -0.25,
    };
    let json = serde_json::to_string(&compiled.dae).unwrap();
    let mut missing: serde_json::Value = serde_json::from_str(&json).unwrap();
    missing["external_tables"][0]
        .as_object_mut()
        .unwrap()
        .remove("axis");
    assert!(serde_json::from_value::<rumoca_ir_dae::Dae>(missing).is_err());
    let dae: rumoca_ir_dae::Dae = serde_json::from_str(&json).unwrap();
    assert_eq!(dae.external_tables()[0].axis, axis);

    assert_solve_axis(&dae, axis);
}

fn assert_solve_axis(dae: &rumoca_ir_dae::Dae, axis: rumoca_core::TableAxis) {
    let model = rumoca_sim::lower_dae_for_simulation(dae, &SimOptions::default()).unwrap();
    let wire = serde_json::to_string(&solve_model_wire(&model).unwrap()).unwrap();
    let replay = deserialize_solve_model(&mut serde_json::Deserializer::from_str(&wire)).unwrap();
    assert_eq!(replay.external_tables.as_slice()[0].axis, axis);
}

#[test]
fn the_constructor_abi_determines_both_time_roles() {
    let renamed = source(
        "[0, 3; 1, 4], 0.5, {2}, 1, 1, 3",
        "Real y = readValue(handle, 1, time, 10, 10);",
    )
    .replace("startTime", "activation")
    .replace("shiftTime", "origin");
    let axis = |text| compile(text).dae.external_tables()[0].axis;
    assert_eq!(
        axis(&renamed),
        rumoca_core::TableAxis::Time {
            start: 0.5,
            shift: 3.0
        }
    );

    let legacy = renamed
        .replace("CombiTimeTable_init3(", "CombiTimeTable_init(")
        .replace(", origin, 1, false, \",\", 0);", ");");
    assert_eq!(
        axis(&legacy),
        rumoca_core::TableAxis::Time {
            start: 0.5,
            shift: 0.5
        }
    );
}

#[test]
fn a_time_constructor_cannot_take_the_plain_1d_operand_layout() {
    let malformed = source(
        "[0, 3; 1, 4], 0.5, {2}, 1, 1, 3",
        "Real y = readValue(handle, 1, time, 10, 10);",
    )
    .replace("size(table, 2), startTime,", "size(table, 2),")
    .replace(", shiftTime, 1, false, \",\", 0);", ");");
    let error = rumoca::Compiler::new()
        .model("Test.Probe")
        .compile_str(&malformed, "missing_time_operands.mo")
        .expect_err("the columns array cannot serve as startTime");
    assert!(error.to_string().contains("startTime"), "{error}");
}

#[test]
fn initialized_time_axis_follows_each_experiment_and_its_event_clock() {
    let model = format!(
        "parameter Real origin(fixed = false);
         parameter Real activation = origin + 0.5;
         parameter Real offset = origin + 1;
         {SCHEDULED}
         initial equation
           origin = time;"
    );
    let compiled = compile_table("[0, 3; 1, 4; 3, 5], activation, {2}, 1, 1, offset", &model);
    let json = serde_json::to_vec(&compiled.dae).unwrap();
    let dae: rumoca_ir_dae::Dae = serde_json::from_slice(&json).unwrap();
    assert_solve_axis(&dae, rumoca_core::TableAxis::TimeParameters);
    for start in [0.0, 4.0] {
        let sim = simulate_dae_with_diagnostics(
            &dae,
            &SimOptions {
                t_start: start,
                t_end: start + 3.,
                dt: Some(0.25),
                ..SimOptions::default()
            },
        )
        .unwrap();
        for (time, value, next) in [
            (0.25, 0.0, 0.5),
            (0.5, 3.0, 1.0),
            (1.5, 3.5, 2.0),
            (2.25, 4.125, 4.0),
        ] {
            assert_eq!(sample(&sim, "u", start + time), value);
            assert_eq!(sample(&sim, "next", start + time), start + next);
        }
    }
}

#[test]
fn a_periodic_clock_can_depend_on_the_initial_cycle_and_time_scale() {
    let compiled = compile_table(
        "[0, 3; 1, 7; 2, 3], activation / scale, {2}, 3, 3, offset / scale",
        "parameter Real scale = 2;
         parameter Real period = 2 * scale;
         parameter Real origin(fixed = false);
         parameter Real activation = if period > 0 then origin else 0;
         parameter Real offset = activation;
         discrete Real next(start = 0, fixed = true);
         Real u = readValue(handle, 1, time / scale, next, pre(next));
       initial equation
         origin = integer(time / period) * period;
       equation
         when {time >= pre(next) * scale, initial()} then
           next = nextEvent(handle, time / scale);
         end when;",
    );
    let sim = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_start: 9.0,
            t_end: 13.0,
            dt: Some(0.25),
            ..SimOptions::default()
        },
    )
    .unwrap();
    for (time, value, event) in [
        (9., 3., 5.),
        (10., 7., 6.),
        (11.75, 7., 6.),
        (12.25, 3., 7.),
    ] {
        assert_eq!(sample(&sim, "u", time), value, "at {time}");
        assert_eq!(sample(&sim, "next", time), event, "at {time}");
    }
}

#[test]
fn a_table_constructor_cannot_take_a_continuously_changing_clock() {
    let text = source(
        "[0, 3; 1, 4], time, {2}, 1, 1, 0",
        "Real y = readValue(handle, 1, time, 10, 10);",
    );
    let error = rumoca::Compiler::new()
        .model("Test.Probe")
        .compile_str(&text, "continuous_clock.mo")
        .expect_err("a table clock must have at most parameter variability");
    assert!(error.to_string().contains("parameter"), "{error}");
}

#[test]
fn a_clock_operand_must_replay_as_a_checked_parameter_expression() {
    let compiled = compile_table(
        "[0, 3; 1, 4], 0, {2}, 1, 1, origin",
        "parameter Real origin(fixed = false);
         Real y = readValue(handle, 1, time, 10, 10);
       initial equation
         origin = time;",
    );
    let mut wire = serde_json::to_value(&compiled.dae).unwrap();
    let clock = wire["storage"]["variables"]
        .as_array_mut()
        .unwrap()
        .iter_mut()
        .map(|v| &mut v["attributes"]["table_clock"])
        .find(|clock| !clock.is_null())
        .expect("timing operands belong to the handle");
    clock["shift"] = serde_json::json!(u32::MAX);
    assert!(serde_json::from_value::<rumoca_ir_dae::Dae>(wire).is_err());
}
