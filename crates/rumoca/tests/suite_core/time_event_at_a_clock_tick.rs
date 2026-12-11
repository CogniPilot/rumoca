//! An unclocked `when` whose time relation switches on the instant a periodic
//! clock ticks: the simulation handles both in one event (MLS 8.6: the
//! equations of an instant are solved together). The clocked owners read the
//! value the unclocked owner takes at this instant, while `pre` of that value
//! stays its event-entry value. Entering the time event and the tick as two
//! separate events would instead make `pre(b)` read 5 at the tick.
//!
//! The first row pins the order a generated component copies: its clocked pass
//! of a tick reads the unclocked owners of the same event once they have
//! settled. The others check that the C profile issues that order, and refuses
//! a case it would observe late.

use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae};

const TIME_EVENT_AT_A_TICK: &str = r#"
model TimeEventAtATick
  discrete Real b(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  discrete Real q(start = -1, fixed = true);
equation
  when time >= 0.4 then
    b = pre(b) + 5;
  end when;
  when sample(0, 0.2) then
    r = b;
    q = pre(b);
  end when;
end TimeEventAtATick;
"#;

/// `name` in the last row the trace records at `time` (the settled value).
fn settled_at(sim: &rumoca_sim::SimResult, name: &str, time: f64) -> f64 {
    let column = sim
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("trace must contain `{name}`; names = {:?}", sim.names));
    let index = sim
        .times
        .iter()
        .rposition(|candidate| *candidate == time)
        .unwrap_or_else(|| panic!("trace must contain a row at time {time}"));
    sim.data[column][index]
}

#[test]
fn a_tick_on_a_time_event_reads_the_instant_value_and_the_entry_pre() {
    let compiled = rumoca::Compiler::new()
        .model("TimeEventAtATick")
        .compile_str(TIME_EVENT_AT_A_TICK, "time_event_at_a_tick.mo")
        .expect("the model compiles");
    let sim = simulate_dae(
        &compiled.dae,
        &SimOptions {
            solver_mode: SimSolverMode::RkLike,
            t_end: 1.0,
            dt: Some(0.1),
            ..SimOptions::default()
        },
    )
    .expect("the model simulates");
    let at = |name, time| settled_at(&sim, name, time);

    // The tick at 0.2 sees the time relation still false.
    assert_eq!((at("b", 0.2), at("r", 0.2), at("q", 0.2)), (0.0, 0.0, 0.0));
    // At 0.4 the tick reads b as this instant sets it, and pre(b) as the event
    // entry held it: one event, not a time event and then a separate tick.
    assert_eq!(
        (at("b", 0.4), at("r", 0.4), at("q", 0.4)),
        (5.0, 5.0, 0.0),
        "the 0.4 tick must read b = 5 from the same instant with pre(b) = 0"
    );
    // The next tick sees the committed value as its pre.
    assert_eq!((at("b", 0.6), at("r", 0.6), at("q", 0.6)), (5.0, 5.0, 5.0));
}

/// A state event at 0.2 on the tick of a 0.2 s clock whose reader goes through
/// an intermediate: rendered for C.
const STATE_EVENT_AT_A_TICK: &str = r#"
model StateEventAtATick
  Real x(start = -0.2, fixed = true);
  discrete Real b(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  Integer k;
equation
  der(x) = 1;
  when x >= 0 then
    b = pre(b) + 5;
  end when;
  k = integer(b) + 1;
  when sample(0, 0.2) then
    r = k + pre(b);
  end when;
end StateEventAtATick;
"#;

fn fmi3_model_c(source: &str, model: &str) -> Result<String, String> {
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .expect("the model compiles");
    let files = rumoca::render_target_files(&compiled, model, "fmi3", None)
        .map_err(|error| format!("{error:#}"))?;
    Ok(files
        .into_iter()
        .find(|file| file.path == "sources/model.c")
        .expect("the component has a model.c")
        .content)
}

/// The profile issues the event as settle, walk, settle, and the component
/// prints exactly that: the walk reads the settled unclocked owners, and the
/// last settle lets unclocked readers see the walk's owners.
#[test]
fn the_c_event_settles_walks_and_settles_in_the_issued_order() {
    let source = fmi3_model_c(STATE_EVENT_AT_A_TICK, "StateEventAtATick").unwrap();
    let (_, iterate) = source
        .split_once("Status rmc_event_iterate_passes(ModelInstance* m, bool canonicalize) {")
        .expect("the component iterates its events");
    let steps: Vec<&str> = iterate
        .lines()
        .take_while(|line| !line.contains("event_action_params") && !line.contains("check_"))
        .filter_map(|line| {
            if line.contains("rmc_event_settle(m)") {
                Some("settle")
            } else if line.contains("rmc_clocked_pass(m)") {
                Some("walk")
            } else {
                None
            }
        })
        .collect();
    assert_eq!(steps, ["settle", "walk", "settle"]);
}

/// The same reader when a time relation switches `b` at 0.4, on a tick: the
/// component would observe that instant on its pre-event side, so the profile
/// refuses the model instead of printing a late trace.
#[test]
fn the_c_profile_refuses_an_intermediate_read_on_a_tick_at_a_time_event() {
    let source = STATE_EVENT_AT_A_TICK
        .replace("when x >= 0 then", "when time >= 0.4 then")
        .replace("StateEventAtATick", "TimeEventAtATickC");
    let error = fmi3_model_c(&source, "TimeEventAtATickC").expect_err("the profile refuses it");
    assert!(
        error.contains("coincides with a scheduled time event"),
        "{error}"
    );
}
