//! `--emit flat-mo` prints the Flat model through the built-in flat-modelica
//! template, which prints `when` chains and algorithm sections: the printed
//! model recompiles and simulates bit for bit like its source. The DAE dump is
//! held to the dae-modelica target's capability gate, whose template does not
//! print events, so such a model is refused by name instead of printed with
//! those sections missing.

use std::process::Command;

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

const SAMPLED: &str = "model Counter
  Integer n(start = 0);
equation
  when sample(0, 0.1) then
    n = pre(n) + 1;
  end when;
end Counter;
";

/// `Counter` with a continuous state and an algorithm section that reads the
/// sampled counter.
const SAMPLED_WITH_ALGORITHM: &str = "model Counter
  Integer n(start = 0);
  Real x(start = 0, fixed = true);
  Real y;
equation
  der(x) = 1 - 0.5 * x;
  when sample(0, 0.1) then
    n = pre(n) + 1;
  end when;
algorithm
  y := 2 * x;
  if n > 3 then
    y := y + n;
  end if;
end Counter;
";

/// `Counter` whose `when` clause also assigns array elements, asserts, and
/// branches into a multi-output call.
const SAMPLED_FORMS: &str = "model Counter
  function split
    input Real u;
    output Real a;
    output Real b;
  algorithm
    a := u;
    b := 2 * u;
  end split;
  Integer n(start = 0);
  Real v[2](each start = 0);
  Real a(start = 0);
  Real b(start = 0);
equation
  when sample(0, 0.1) then
    n = pre(n) + 1;
    v[1] = pre(v[1]) + 1;
    v[2] = pre(v[2]) + pre(n);
    assert(pre(n) < 100, \"the counter stays small\");
    if pre(n) > 3 then
      (a, b) = split(pre(n));
    else
      (a, b) = split(-pre(n));
    end if;
  end when;
end Counter;
";

/// `rumoca compile Counter.mo --model Counter --emit <emit>` on `source`.
fn dump(source: &str, emit: &str) -> std::process::Output {
    let dir = tempfile::tempdir().expect("tempdir");
    let file = dir.path().join("Counter.mo");
    std::fs::write(&file, source).expect("write model");
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .arg("compile")
        .arg(&file)
        .args(["--model", "Counter", "--emit", emit, "--cache-dir"])
        .arg(dir.path().join("cache"))
        .output()
        .unwrap_or_else(|error| panic!("run rumoca compile: {error}"))
}

/// Names, times and traces of `Counter` in `source` over [0, 1].
fn simulate(source: &str, label: &str) -> (Vec<String>, Vec<f64>, Vec<Vec<f64>>) {
    let compiled = Compiler::new()
        .model("Counter")
        .compile_str(source, "Counter.mo")
        .unwrap_or_else(|error| panic!("{label} compiles: {error:?}\n{source}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{label} simulates: {error:?}"));
    (result.names, result.times, result.data)
}

fn bits(values: &[f64]) -> Vec<u64> {
    values.iter().map(|value| value.to_bits()).collect()
}

#[test]
fn a_flat_modelica_dump_prints_a_when_clause_that_round_trips() {
    let output = dump(SAMPLED_WITH_ALGORITHM, "flat-mo");
    let printed = String::from_utf8_lossy(&output.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    assert!(
        printed.contains("when sample(0, 0.1) then") && printed.contains("end when;"),
        "the dump prints the when chain:\n{printed}"
    );
    assert!(
        printed.contains("algorithm"),
        "the dump prints the algorithm section:\n{printed}"
    );

    let (names, times, data) = simulate(SAMPLED_WITH_ALGORITHM, "the source");
    let (printed_names, printed_times, printed_data) = simulate(&printed, "the printed model");
    assert_eq!(printed_names, names);
    assert_eq!(bits(&printed_times), bits(&times), "event and output times");
    for ((name, trace), printed_trace) in names.iter().zip(&data).zip(&printed_data) {
        assert_eq!(bits(printed_trace), bits(trace), "trace of {name}");
    }
    let n = names
        .iter()
        .position(|name| name == "n")
        .expect("n is traced");
    assert!(
        data[n].last().is_some_and(|last| *last > 3.0),
        "the counter advances past the algorithm's branch: {:?}",
        data[n]
    );
}

/// Every source form a `when` clause holds prints as written: an element
/// assignment, an assertion, an if-equation and a multi-output call. The
/// printed model simulates bit for bit like its source.
#[test]
fn a_flat_modelica_dump_prints_every_when_equation_form() {
    let output = dump(SAMPLED_FORMS, "flat-mo");
    let printed = String::from_utf8_lossy(&output.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    for form in ["assert(", "end if;", "(a, b) = "] {
        assert!(
            printed.contains(form),
            "the dump prints `{form}`:\n{printed}"
        );
    }
    let (names, times, data) = simulate(SAMPLED_FORMS, "the source");
    let (printed_names, printed_times, printed_data) = simulate(&printed, "the printed model");
    assert_eq!(printed_names, names);
    assert_eq!(bits(&printed_times), bits(&times), "event and output times");
    for ((name, trace), printed_trace) in names.iter().zip(&data).zip(&printed_data) {
        assert_eq!(bits(printed_trace), bits(trace), "trace of {name}");
    }
}

/// The DAE dump is held to the dae-modelica target's gate: its template does
/// not print events.
#[test]
fn a_dae_modelica_dump_refuses_events_it_cannot_print() {
    let output = dump(SAMPLED, "dae-mo");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "{stdout}");
    assert!(stderr.contains("unsupported-feature:events"), "{stderr}");
}
