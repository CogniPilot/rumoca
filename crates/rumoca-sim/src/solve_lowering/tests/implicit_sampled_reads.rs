use super::{column, compile};
use crate::{SimOptions, simulate_dae};

/// A sampled meter reading a value that only an implicit row defines must not
/// observe the value from before this tick: an ordinary same-instant read
/// consumes this instant's value (MLS 8.6; SPEC_0046 SDO-001/SDO-002). The
/// construction either refreshes it in order or rejects the read; it never
/// silently falls back to the entry value.
fn meter_model(binding: &str) -> String {
    format!(
        concat!(
            "model Implicit\n",
            "  model Meter\n",
            "    input Real load;\n",
            "    discrete Real count(start=0, fixed=true);\n",
            "  algorithm\n",
            "    when sample(1, 1) then\n",
            "      count := pre(count) + (if load > 0.5 then 1 else 0);\n",
            "    end when;\n",
            "  end Meter;\n",
            "  discrete Real state(start=0, fixed=true);\n",
            "  Real working = if state > 0.5 then 1 else 0;\n",
            "  Meter meter[2];\n",
            "equation\n",
            "{binding}",
            "algorithm\n",
            "  when sample(1, 1) then\n",
            "    state := 1;\n",
            "  end when;\n",
            "end Implicit;\n",
        ),
        binding = binding
    )
}

fn assert_current_or_rejected(binding: &str) {
    let dae = compile(&meter_model(binding), "Implicit");
    let result = simulate_dae(
        &dae,
        &SimOptions {
            t_end: 3.5,
            dt: Some(0.5),
            max_wall_seconds: Some(10.0),
            ..SimOptions::default()
        },
    );
    let result = match result {
        Ok(result) => result,
        Err(error) => {
            let message = format!("{error:#}");
            // Rejected as unrefreshable, or as a same-tick algebraic loop.
            assert!(
                message.contains("cannot be refreshed inside the clock partition")
                    || message.contains("form an algebraic loop with no pre()/previous() boundary"),
                "{binding}: rejected for an unexpected reason: {message}"
            );
            return;
        }
    };
    for name in ["meter[1].count", "meter[2].count"] {
        let count = column(&result, name);
        for (k, time) in result.times.iter().enumerate() {
            assert!(
                (count[k] - time.floor()).abs() < 1e-12,
                "{binding}: {name} at t={time} is {} but {} ticks saw the machine working: {count:?}",
                count[k],
                time.floor()
            );
        }
    }
}

#[test]
fn scaled_loop_rows_are_current_or_rejected() {
    assert_current_or_rejected(
        "  for k in 1:2 loop\n    2 * meter[k].load = 2 * working;\n  end for;\n",
    );
}

#[test]
fn scaled_scalar_rows_are_current_or_rejected() {
    assert_current_or_rejected(
        "  2 * meter[1].load = 2 * working;\n  meter[2].load + 0 = working;\n",
    );
}

#[test]
fn implicit_loop_rows_are_current_or_rejected() {
    assert_current_or_rejected(
        "  for k in 1:2 loop\n    meter[k].load + 0.1 * sin(meter[k].load) = working + 0.1 * sin(working);\n  end for;\n",
    );
}

#[test]
fn algebraic_loop_rows_are_current_or_rejected() {
    // Each row is explicit, but they define each other: no ordered refresh
    // evaluates them, so the loop must not be treated as exact definitions.
    assert_current_or_rejected(concat!(
        "  meter[1].load = 0.5 * meter[2].load + 0.5 * working;\n",
        "  meter[2].load = 0.5 * meter[1].load + 0.5 * working;\n",
    ));
}

#[test]
fn algebraic_loop_in_a_for_family_is_current_or_rejected() {
    // The same loop written as one `for` family: only the matched rows name
    // these definitions, so their own cycle check must catch it.
    assert_current_or_rejected(concat!(
        "  for k in 1:2 loop\n",
        "    meter[k].load = 0.5 * meter[3 - k].load + 0.5 * working;\n",
        "  end for;\n",
    ));
}
