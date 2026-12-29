//! A dynamic time event is observed at its right limit (`time >= c` holds
//! exactly at `c`). That observation is the same event, so it starts again
//! from the event-entry discrete values: a `when` body runs once, and a
//! condition that fell during the event is not seen to rise. OpenModelica
//! keeps `t_start = 0` in both models.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model RightLimit
  Boolean enableFire;
  discrete Real t_start(start = 0, fixed = true);
  Boolean done(start = false, fixed = true);
equation
  enableFire = not pre(done);
  when enableFire then
    t_start = time;
  end when;
  when time >= 1 then
    done = true;
  end when;
end RightLimit;
model Timer
  parameter Real waitTime = 1;
  Boolean enableFire;
  discrete Real t_start;
  Boolean fire;
  Boolean done(start = false, fixed = true);
initial equation
  pre(t_start) = time;
  pre(enableFire) = false;
equation
  enableFire = not pre(done);
  when enableFire then
    t_start = time;
  end when;
  fire = enableFire and time >= t_start + waitTime;
  when fire then
    done = true;
  end when;
end Timer;
"#;

#[test]
fn a_right_limit_observation_runs_each_when_body_once() {
    for model in ["RightLimit", "Timer"] {
        let compiled = Compiler::new()
            .model(model)
            .compile_str(SOURCE, "RightLimit.mo")
            .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 2.0,
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("{model} simulates: {error}"));
        let last = |name: &str| {
            let index = result
                .names
                .iter()
                .position(|candidate| candidate == name)
                .unwrap_or_else(|| panic!("{name} is recorded"));
            *result.data[index].last().expect("samples")
        };
        assert_eq!(last("t_start"), 0.0, "{model}: the when body ran again");
        assert_eq!(last("done"), 1.0, "{model}");
        assert_eq!(last("enableFire"), 0.0, "{model}");
    }
}

/// MLS §3.7.5, §8.5: a continuous pre read keeps the event's left limit
/// across both the scheduled instant and its right-limit observation.
#[test]
fn a_scheduled_when_reads_continuous_pre_on_the_left_of_the_jump() {
    let source = r#"
model PreAtJump
  Real u = if time < 0.5 then time else -1;
  discrete Real before(start = 0, fixed = true);
  discrete Real after(start = 0, fixed = true);
equation
  when time >= 0.5 then
    before = pre(u);
    after = u;
  end when;
end PreAtJump;
"#;
    let compiled = Compiler::new()
        .model("PreAtJump")
        .compile_str(source, "PreAtJump.mo")
        .expect("a continuous pre read inside a when compiles");
    for mode in [
        rumoca_sim::SimSolverMode::Bdf,
        rumoca_sim::SimSolverMode::RkLike,
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 1.0,
                dt: Some(0.2),
                solver_mode: mode,
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("PreAtJump simulates on {mode:?}: {error}"));
        for (name, expected) in [("before", 0.5), ("after", -1.0)] {
            assert_value_after_the_jump(&result, name, expected, mode);
        }
    }
}

fn assert_value_after_the_jump(
    result: &SimResult,
    name: &str,
    expected: f64,
    mode: rumoca_sim::SimSolverMode,
) {
    let index = result
        .names
        .iter()
        .position(|s| s == name)
        .expect("recorded");
    let values = &result.data[index];
    assert_eq!(values.len(), result.times.len());
    assert_eq!(values.first(), Some(&0.0));
    for (&time, &value) in result.times.iter().zip(values) {
        if time > 0.5 {
            assert!(
                (value - expected).abs() <= f64::EPSILON,
                "{mode:?}: {name} at {time} was {value}"
            );
        }
    }
    assert!(result.times.last().is_some_and(|&time| time > 0.5));
}
