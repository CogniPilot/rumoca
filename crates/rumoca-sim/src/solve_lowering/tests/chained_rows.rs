use super::{column, compile};
use crate::{SimOptions, simulate_dae};

/// A coordinate whose rows read other rows of the same coordinate, read by a
/// sampled producer that fires at the same instant as the producer it depends
/// on. MLS §8.6 solves both together, so the reader sees this tick's value:
/// `a` counts ticks of the 0.01 s clock (1 at t = 0, 3 at t = 0.02, 5 at
/// t = 0.04), and `r`, sampled every 0.02 s, must read twice that. A stale read
/// would give 4 and 8.
fn chained_model(name: &str, rows: &str, read: &str) -> String {
    format!(
        concat!(
            "model {name}\n",
            "  discrete Real a(start = 0, fixed = true);\n",
            "  discrete Real r(start = 0, fixed = true);\n",
            "{rows}",
            "equation\n",
            "  when sample(0, 0.01) then\n",
            "    a = pre(a) + 1;\n",
            "  end when;\n",
            "  when sample(0, 0.02) then\n",
            "    r = {read};\n",
            "  end when;\n",
            "end {name};\n",
        ),
        name = name,
        rows = rows,
        read = read,
    )
}

fn simulate(name: &str, rows: &str, read: &str) -> Result<crate::SimResult, String> {
    let dae = compile(&chained_model(name, rows, read), name);
    simulate_dae(
        &dae,
        &SimOptions {
            t_end: 0.05,
            dt: Some(0.01),
            max_wall_seconds: Some(10.0),
            ..SimOptions::default()
        },
    )
    .map_err(|error| format!("{error:#}"))
}

/// `r` between events: after the ticks at 0.02 and 0.04.
fn assert_current(name: &str, rows: &str, read: &str, factor: f64) {
    let result = simulate(name, rows, read).unwrap_or_else(|error| panic!("{name}: {error}"));
    let r = column(&result, "r");
    for (time, ticks) in [(0.03, 3.0), (0.05, 5.0)] {
        let k = result
            .times
            .iter()
            .position(|t| (t - time).abs() < 1e-9)
            .unwrap_or_else(|| panic!("{name}: no output at t = {time}"));
        assert_eq!(
            r[k].to_bits(),
            (factor * ticks).to_bits(),
            "{name}: r at t = {time} is {}, expected {} (stale: {})",
            r[k],
            factor * ticks,
            factor * (ticks - 1.0)
        );
    }
}

fn assert_unrefreshable(name: &str, rows: &str, read: &str) {
    let error = match simulate(name, rows, read) {
        Ok(_) => panic!("{name}: must be refused, not simulated"),
        Err(error) => error,
    };
    assert!(
        error.contains("cannot be refreshed inside the clock partition"),
        "{name}: refused for an unexpected reason: {error}"
    );
}

#[test]
fn a_row_read_from_an_earlier_row_of_its_coordinate_is_current() {
    assert_current(
        "ScalarChain",
        "  Real m[2, 3];\nequation\n  m[1, :] = {a, 0, 0};\n  m[2, :] = m[1, :] + {a, 0, 0};\n",
        "m[2, 1]",
        2.0,
    );
}

#[test]
fn rows_of_one_coordinate_without_a_chain_stay_current() {
    assert_current(
        "RowsFromArray",
        "  Real m[2, 3];\nequation\n  m[1, :] = {a, 0, 0};\n  m[2, :] = 2*{a, 0, 0};\n",
        "m[2, 1]",
        2.0,
    );
}

#[test]
fn a_row_read_from_a_later_row_is_ordered_by_its_reads() {
    // Row 1 reads row 2: row-major order would read row 2 stale.
    assert_current(
        "Reverse",
        "  Real m[2, 3];\nequation\n  m[1, :] = m[2, :] + {a, 0, 0};\n  m[2, :] = {a, 0, 0};\n",
        "m[1, 1]",
        2.0,
    );
}

#[test]
fn a_for_loop_recurrence_is_current() {
    // m[i] = i*a; read m[4] = 4*a. Each row's self-read is resolved at the
    // loop's domain point.
    assert_current(
        "Recurrence",
        "  Real m[4];\nequation\n  m[1] = a;\n  for i in 2:4 loop\n    m[i] = m[i - 1] + a;\n  end for;\n",
        "m[4]",
        4.0,
    );
}

#[test]
fn an_algorithm_reader_refreshes_the_rows_in_their_issued_order() {
    // An algorithm reader issues the coordinate's scalars as intermediate rows
    // read from their slots, so here the issued order itself decides the value:
    // r = m[1,1] + m[2,1] = 2a + a. Row-major order would read m[2,1] stale
    // while refreshing m[1,1] and give 8 and 14.
    let source = concat!(
        "model SharedAlgorithm\n",
        "  discrete Real a(start = 0, fixed = true);\n",
        "  discrete Real r(start = 0, fixed = true);\n",
        "  Real m[2, 3];\n",
        "equation\n",
        "  when sample(0, 0.01) then\n",
        "    a = pre(a) + 1;\n",
        "  end when;\n",
        "  m[1, :] = m[2, :] + {a, 0, 0};\n",
        "  m[2, :] = {a, 0, 0};\n",
        "algorithm\n",
        "  when sample(0, 0.02) then\n",
        "    r := m[1, 1];\n",
        "    r := r + m[2, 1];\n",
        "  end when;\n",
        "end SharedAlgorithm;\n",
    );
    let dae = compile(source, "SharedAlgorithm");
    let result = simulate_dae(
        &dae,
        &SimOptions {
            t_end: 0.05,
            dt: Some(0.01),
            max_wall_seconds: Some(10.0),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("SharedAlgorithm: {error:#}"));
    let r = column(&result, "r");
    for (time, expected) in [(0.03, 9.0_f64), (0.05, 15.0)] {
        let k = result
            .times
            .iter()
            .position(|t| (t - time).abs() < 1e-9)
            .unwrap_or_else(|| panic!("SharedAlgorithm: no output at t = {time}"));
        assert_eq!(
            r[k].to_bits(),
            expected.to_bits(),
            "SharedAlgorithm: r at t = {time} is {}, expected {expected}",
            r[k]
        );
    }
}

#[test]
fn rows_that_read_one_another_stay_refused() {
    // An algebraic loop inside one coordinate has no ordered refresh.
    assert_unrefreshable(
        "ElementCycle",
        "  Real m[2];\nequation\n  m[1] = m[2] + a;\n  m[2] = 0.5*m[1] + a;\n",
        "m[1]",
    );
}

#[test]
fn a_self_read_through_a_run_time_subscript_stays_refused() {
    // m[k] may name m[2] itself, so it is read as every scalar of m.
    assert_unrefreshable(
        "DynamicSelf",
        "  discrete Integer k(start = 1, fixed = true);\n  Real m[2];\nequation\n  m[1] = a;\n  m[2] = m[k] + a;\n",
        "m[2]",
    );
}
