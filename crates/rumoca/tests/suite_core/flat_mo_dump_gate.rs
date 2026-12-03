//! `--emit flat-mo` prints the Flat model through the built-in flat-modelica
//! template, which does not print `when` chains or algorithm sections. The dump
//! is held to the same capability gate as that target, so such a model is
//! refused by name instead of printed with those sections missing; the DAE
//! dump is held to the dae-modelica target's gate likewise.

use std::process::Command;

const SAMPLED: &str = "model Counter
  Integer n(start = 0);
equation
  when sample(0, 0.1) then
    n = pre(n) + 1;
  end when;
end Counter;
";

/// `rumoca compile Counter.mo --model Counter --emit <emit>`.
fn dump(emit: &str) -> std::process::Output {
    let dir = tempfile::tempdir().expect("tempdir");
    let file = dir.path().join("Counter.mo");
    std::fs::write(&file, SAMPLED).expect("write model");
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .arg("compile")
        .arg(&file)
        .args(["--model", "Counter", "--emit", emit, "--cache-dir"])
        .arg(dir.path().join("cache"))
        .output()
        .unwrap_or_else(|error| panic!("run rumoca compile: {error}"))
}

#[test]
fn a_flat_modelica_dump_refuses_a_when_clause_it_cannot_print() {
    let output = dump("flat-mo");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "{stdout}");
    assert!(stderr.contains("unsupported-feature:events"), "{stderr}");
}

/// The DAE dump is held to the dae-modelica target's gate the same way: its
/// template does not print events.
#[test]
fn a_dae_modelica_dump_refuses_events_it_cannot_print() {
    let output = dump("dae-mo");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "{stdout}");
    assert!(stderr.contains("unsupported-feature:events"), "{stderr}");
}
