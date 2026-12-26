//! Ordered discrete model loops (MLS §§11.1.2 and 11.2.4, FLAT-C10).

use rumoca_compile::compile::Session;
use rumoca_core::Statement;
use rumoca_sim::{SimOptions, SimResult, simulate_dae};

fn session(source: &str) -> Session {
    let mut session = Session::default();
    session.add_document("Probe.mo", source).unwrap();
    session
}

fn simulate(source: &str) -> SimResult {
    let model = session(source).compile_model("Probe").unwrap();
    simulate_dae(
        &model.dae,
        &SimOptions {
            t_end: 0.75,
            dt: Some(0.0625),
            ..SimOptions::default()
        },
    )
    .unwrap()
}

fn column<'a>(result: &'a SimResult, name: &str) -> &'a [f64] {
    let index = result
        .names
        .iter()
        .position(|value| value == name)
        .unwrap_or_else(|| panic!("missing {name}"));
    &result.data[index]
}

const EXIT: &str = r#"
model Probe
  parameter Integer n = 4;
  Integer stopAt;
  Integer q[n](each start = 9, each fixed = true);
  output Integer y[n];
algorithm
  stopAt := 3;
  for i in 1:n loop
    if i == stopAt then
      break;
    elseif i == 1 then
      q[i] := 10;
    else
      q[i] := 10 + i;
    end if;
  end for;
  y := q;
end Probe;
"#;

#[test]
fn exits_leave_the_breaking_and_later_elements_at_entry() {
    for (stop, expected) in [
        (1, [9., 9., 9., 9.]),
        (3, [10., 12., 9., 9.]),
        (5, [10., 12., 13., 14.]),
    ] {
        let source = EXIT.replace("stopAt := 3", &format!("stopAt := {stop}"));
        let result = simulate(&source);
        for (element, value) in expected.iter().enumerate() {
            for name in ["q", "y"] {
                let actual = column(&result, &format!("{name}[{}]", element + 1));
                assert_eq!(actual.last(), Some(value), "{name}, stop {stop}");
            }
        }
    }
}

#[test]
fn moving_the_loop_preserves_the_domain_and_uses_a_fresh_function() {
    let source = EXIT.replace("n = 4", "n = 4096");
    let flat = session(&source)
        .compile_model_flat_strict_reachable_uncached_with_recovery("Probe")
        .unwrap();
    assert!(flat.algorithms.is_empty());
    let functions = flat
        .functions
        .values()
        .filter(|function| {
            function
                .body
                .iter()
                .any(|statement| matches!(statement, Statement::For { .. }))
        })
        .collect::<Vec<_>>();
    let [function] = functions.as_slice() else {
        panic!("one compact loop owner")
    };
    assert!(function.pure && function.instance_id.is_some());
    assert_eq!(function.outputs.len(), 2);
    assert_eq!(function.outputs[1].dimensions(), &[4096]);
    assert!(function.body.len() <= 4);
}

#[test]
fn model_history_and_initial_observations_stay_in_the_caller() {
    let source = r#"
model Probe
  Boolean active = time >= 0.25;
  Integer stopAt(start = 1, fixed = true);
  Integer q[3](each start = 7, each fixed = true);
  Integer copy[3](each start = 2, each fixed = true);
algorithm
  if initial() or change(active) then
    if initial() then
      stopAt := 2;
    elseif edge(active) then
      stopAt := 3;
    end if;
    for i in 1:3 loop
      if i == stopAt then break; end if;
      q[i] := stopAt + i;
    end for;
  end if;
  copy := q;
end Probe;
"#;
    let result = simulate(source);
    for name in ["q", "copy"] {
        for (index, expected) in [(1, (3., 4.)), (2, (7., 5.)), (3, (7., 7.))] {
            let values = column(&result, &format!("{name}[{index}]"));
            assert_eq!((values[0], *values.last().unwrap()), expected);
        }
    }
}

#[test]
fn effects_and_observations_of_intermediate_writes_keep_the_model_owner() {
    for replacement in [
        "assert(stopAt > 0, \"positive\"); break;",
        "if change(stopAt) then break; end if;",
    ] {
        let source = EXIT.replace("break;", replacement);
        let flat = session(&source)
            .compile_model_flat_strict_reachable_uncached_with_recovery("Probe")
            .unwrap();
        assert_eq!(flat.algorithms.len(), 1);
    }
}
