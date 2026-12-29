//! Native time tables with a stand-alone external object. No library is loaded.

use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

fn simulate(table: &str, model: &str) -> SimResult {
    let source = format!(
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
    );
    let compiled = rumoca::Compiler::new()
        .model("Test.Probe")
        .compile_str(&source, "native_time_tables.mo")
        .expect("the native time table constructor binds its handle");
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
