//! FMI Co-Simulation scan bounds for state-free Modelica models.

const SOURCE: &str = r#"
package HeldInterval
  model ClockInputRoot
    function tick
      input Real x[2];
      input Real u;
      output Real y[2];
    algorithm
      y := {x[1] + 1, x[2] + (if u > 0.5 then 10 else 1)};
    end tick;
    input Real u = 0;
    output Boolean high = u > 0.5;
    discrete Real q[2](start={0,0}, each fixed=true);
    output Real total = q[2];
    output Integer rises(start=0, fixed=true);
  equation
    when sample(0.1, 0.1) then
      q = tick(pre(q), u);
    end when;
    when high then
      rises = pre(rises) + 1;
    end when;
  end ClockInputRoot;

  model AliasTimeRoot
    output Real signal = (time - 0.025) * (time - 0.075);
    output Boolean mid = signal < 0;
    output Integer visited(start=0, fixed=true);
  equation
    when mid then
      visited = pre(visited) + 1;
    end when;
  end AliasTimeRoot;

  model InteriorAssertion
    input Real u = 1;
    output Boolean high = u > 0;
  equation
    assert(noEvent(time <= 0.020 or time >= 0.060), "interior accepted assertion");
  end InteriorAssertion;
end HeldInterval;
"#;

#[test]
fn fmi3_shortens_only_proven_held_root_intervals() {
    for (name, held) in [
        ("ClockInputRoot", true),
        ("AliasTimeRoot", false),
        ("InteriorAssertion", false),
    ] {
        let model = format!("HeldInterval.{name}");
        let compiled = rumoca::Compiler::new()
            .model(&model)
            .compile_str(SOURCE, "HeldInterval.mo")
            .unwrap_or_else(|error| panic!("compile {model}: {error:#}"));
        let files = rumoca::render_target_files(&compiled, &model, "fmi3", None).unwrap();
        let implementation = &files
            .iter()
            .find(|file| file.path == "sources/model.c")
            .unwrap()
            .content;
        assert!(
            implementation.contains("#define RMC_EVENT_INDICATORS 1"),
            "{model}"
        );
        assert_eq!(
            implementation
                .contains("if (history_ready && m->rmc_algebraic_direct) scan = INFINITY;"),
            held,
            "{model}"
        );
        if name == "InteriorAssertion" {
            assert!(implementation.contains("check_accepted_assertions_at(m, false)"));
        }
    }
}

/// ME-CLOCK-001: a state-free component whose only time events are its
/// clock's ticks and whose algebraic refresh reads parameters alone steps
/// tick to tick; a continuous state keeps the general step.
#[test]
fn fmi3_steps_only_a_state_free_parameter_refresh_tick_to_tick() {
    const CLOCKED: &str = r#"
package ClockedTick
  model HeldRefresh
    parameter Real k = 2;
    discrete Real x(start = 1, fixed = true);
    Real y = k * x;
    Real z = y + 1;
  equation
    when sample(0.1, 0.1) then
      x = pre(x) + 1;
    end when;
  end HeldRefresh;

  model WithState
    parameter Real k = 2;
    discrete Real x(start = 1, fixed = true);
    Real s(start = 0, fixed = true);
  equation
    der(s) = k * x;
    when sample(0.1, 0.1) then
      x = pre(x) + 1;
    end when;
  end WithState;
end ClockedTick;
"#;
    for (name, tick) in [("HeldRefresh", true), ("WithState", false)] {
        let model = format!("ClockedTick.{name}");
        let compiled = rumoca::Compiler::new()
            .model(&model)
            .compile_str(CLOCKED, "ClockedTick.mo")
            .unwrap_or_else(|error| panic!("compile {model}: {error:#}"));
        let files = rumoca::render_target_files(&compiled, &model, "fmi3", None).unwrap();
        let printed = files
            .iter()
            .any(|file| file.content.contains("rmc_clocked_tick(ModelInstance* m"));
        assert_eq!(printed, tick, "{model}");
    }
}
