//! A function loop whose passes Solve proves independent, and whose work pays
//! for a fork, prints as an OpenMP loop in the FMI 3 C. The fold within each
//! pass stays sequential. Built with and without OpenMP, at one, two and four
//! threads, the unit returns the same bits. The Rust row: the rust-ode module,
//! on a host run in order and on Rayon at 1, 8 and 15 threads, returns the
//! unit's statuses and bits for the same calls.

use std::path::{Path, PathBuf};
use std::process::Command;

const SOURCE: &str = r#"
model ParallelRows
  function weight
    input Real a;
    input Real b;
    output Real w;
  algorithm
    w := sqrt(a * a + b * b + 1);
  end weight;

  function rows "Each pass builds its row in fresh local vectors and writes it once"
    input Real x[64];
    output Real A[64, 64];
  protected
    Real row[64];
    Real scratch[1024] "Large enough to live in the instance workspace";
  algorithm
    for i in 1:64 loop
      row := zeros(64);
      scratch := fill(x[i], 1024);
      for j in 1:64 loop
        row[j] := weight(scratch[i + j], x[j]) / (i + j);
      end for;
      row[i] := 0;
      A[i, :] := row;
    end for;
  end rows;

  function summary "Three readings of the rows, so the unit holds no matrix"
    input Real x[64];
    output Real total;
    output Real first;
    output Real last;
  protected
    Real A[64, 64];
  algorithm
    A := rows(x);
    total := sum(A);
    first := A[1, 2];
    last := A[64, 63];
  end summary;

  input Real u = 1;
  Real total;
  Real first;
  Real last;
equation
  (total, first, last) = summary({u * k for k in 1:64});
end ParallelRows;
"#;

const DRIVER: &str = r#"
#include <stdio.h>
#include <string.h>
#include <stdint.h>
#include "fmi3Functions.h"
int main(void) {
  fmi3Instance m = fmi3InstantiateModelExchange("m", TOKEN, "", fmi3False, fmi3False, NULL, NULL);
  if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) > fmi3Warning
      || fmi3ExitInitializationMode(m) > fmi3Warning) return 2;
  const fmi3ValueReference input = INPUT, outputs[3] = { TOTAL, FIRST, LAST };
  for (int call = 0; call < 3; ++call) {
    double u = 1.25 + 0.5 * call, y[3];
    fmi3Status status = fmi3SetFloat64(m, &input, 1, &u, 1);
    if (status <= fmi3Warning) status = fmi3GetFloat64(m, outputs, 3, y, 3);
    printf("status %d\n", (int)status);
    if (status > fmi3Warning) continue;
    for (int k = 0; k < 3; ++k) { uint64_t bits; memcpy(&bits, &y[k], 8); printf("%016llx\n", (unsigned long long)bits); }
  }
  fmi3FreeInstance(m);
  return 0;
}
"#;

fn headers() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers")
}

/// The quoted value of `attribute` in the first `<tag` element that has
/// `name="{name}"`, or in the root element when `name` is empty.
fn attribute<'a>(description: &'a str, name: &str, attribute: &str) -> &'a str {
    let element = if name.is_empty() {
        description
    } else {
        let at = description
            .find(&format!("name=\"{name}\""))
            .unwrap_or_else(|| panic!("the model description declares {name}"));
        &description[at..]
    };
    let start = element
        .find(&format!("{attribute}=\""))
        .unwrap_or_else(|| panic!("{name} has {attribute}"))
        + attribute.len()
        + 2;
    let length = element[start..].find('"').expect("a closing quote");
    &element[start..start + length]
}

fn build(dir: &Path, description: &str, openmp: bool) -> PathBuf {
    let sources = dir.join("sources");
    let units = std::fs::read_dir(&sources)
        .expect("read the rendered sources")
        .map(|entry| entry.expect("a source entry").path())
        .filter(|path| path.extension().is_some_and(|extension| extension == "c"));
    let binary = dir.join(if openmp { "openmp" } else { "serial" });
    let mut cc = Command::new("cc");
    cc.args(["-std=c11", "-O2", "-w", "-DFMI3_OVERRIDE_FUNCTION_PREFIX=1"])
        .arg(format!(
            "-DTOKEN=\"{}\"",
            attribute(description, "", "instantiationToken")
        ));
    for (name, macro_name) in [
        ("u", "INPUT"),
        ("total", "TOTAL"),
        ("first", "FIRST"),
        ("last", "LAST"),
    ] {
        cc.arg(format!(
            "-D{macro_name}={}",
            attribute(description, name, "valueReference")
        ));
    }
    if openmp {
        cc.arg("-fopenmp");
    }
    let output = cc
        .arg(format!("-I{}", sources.display()))
        .arg(format!("-I{}", headers().display()))
        .args(units)
        .arg(dir.join("driver.c"))
        .arg("-lm")
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("start the C compiler");
    assert!(
        output.status.success(),
        "the unit (OpenMP {openmp}) did not build:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    binary
}

fn run(binary: &Path, threads: Option<usize>) -> String {
    let mut command = Command::new(binary);
    if let Some(threads) = threads {
        command.env("OMP_NUM_THREADS", threads.to_string());
    }
    let output = command.output().expect("run the unit");
    assert!(
        output.status.success(),
        "{} with {threads:?} threads failed: {:?}",
        binary.display(),
        output.status
    );
    String::from_utf8(output.stdout).expect("hexadecimal bits")
}

/// The Rust row: render `model` to rust-ode, check that `forks` folds fork
/// and that every other fold Solve forks states why it runs in order, then
/// make the driver's three calls on the host (its `calls` mode), in order
/// and on Rayon at 1, 8 and 15 threads. Each gives `expected`, the unit's
/// output.
fn rust_row(compiled: &rumoca::CompilationResult, model: &str, forks: usize, expected: &str) {
    let files = rumoca::render_target_files(compiled, model, "rust-ode", None)
        .unwrap_or_else(|error| panic!("render {model} to rust-ode: {error:#}"));
    let module = &files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .expect("a rust-ode module")
        .content;
    // A fold prints once in each refresh that runs it.
    let forked: std::collections::BTreeSet<&str> = module
        .lines()
        .filter(|line| line.contains("passes as one fork"))
        .collect();
    assert_eq!(forked.len(), forks, "{model} rust-ode forks: {forked:?}");
    assert!(
        module
            .lines()
            .filter(|line| line.contains("Solve forks this fold"))
            .all(|line| line.contains("runs in order here: ")),
        "{model}: a fold that runs in order states why"
    );
    let work = tempfile::tempdir().expect("a host directory");
    let host = work.path();
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/rust-ode-rayon-host");
    std::fs::create_dir_all(host.join("src")).expect("create the host sources");
    for file in ["Cargo.toml", "Cargo.lock", "src/main.rs"] {
        std::fs::copy(fixture.join(file), host.join(file)).expect("copy the host");
    }
    std::fs::write(host.join("src/generated.rs"), module).expect("write the module");
    // One target directory per model: the tests run at once, and each host
    // builds the same binary from its own module.
    let target = std::env::var_os("CARGO_TARGET_DIR")
        .map(|root| Path::new(&root).join(format!("rumoca-rust-ode-rayon-host-{model}")))
        .unwrap_or_else(|| host.join("target"));
    let calls = |features: &[&str], threads: &str| {
        let output = Command::new("cargo")
            .args(["run", "--quiet", "--locked", "--manifest-path"])
            .arg(host.join("Cargo.toml"))
            .args(features)
            .args([
                "--",
                "calls",
                "u",
                "total,first,last",
                "1.25",
                "1.75",
                "2.25",
            ])
            .env("CARGO_TARGET_DIR", &target)
            .env("RUSTFLAGS", "-Dwarnings")
            .env("RAYON_NUM_THREADS", threads)
            .output()
            .expect("start cargo");
        assert!(
            output.status.success(),
            "{model}: the rust-ode host failed:\n{}",
            String::from_utf8_lossy(&output.stderr)
        );
        String::from_utf8(output.stdout).expect("hexadecimal bits")
    };
    assert_eq!(calls(&[], "1"), expected, "{model}, rust-ode in order");
    for threads in ["1", "8", "15"] {
        assert_eq!(
            calls(&["--features", "rayon"], threads),
            expected,
            "{model}, rust-ode on {threads} Rayon threads"
        );
    }
}

/// Render `model` of `source` to FMI 3, check the folds that fork, and check
/// that the unit returns the same statuses and bits serial and at one, two and
/// four OpenMP threads. `statuses` are the three calls' FMI statuses. Then the
/// Rust row: rust-ode forks `rust_forks` folds and gives the same output.
/// Returns the rendered pure functions.
fn forks_with_the_same_bits(
    source: &str,
    model: &str,
    [forks, rust_forks]: [usize; 2],
    statuses: [i32; 3],
) -> String {
    let compiled = rumoca::Compiler::new()
        .model(model)
        .numerics(true)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("compile {model}: {error:#}"));
    let files = rumoca::render_target_files(&compiled, model, "fmi3", None)
        .unwrap_or_else(|error| panic!("render {model}: {error:#}"));
    let work = tempfile::tempdir().expect("a work directory");
    std::fs::create_dir_all(work.path().join("sources")).expect("create the sources directory");
    for file in &files {
        std::fs::write(work.path().join(&file.path), &file.content).expect("write a rendered file");
    }
    std::fs::write(work.path().join("driver.c"), DRIVER).expect("write the driver");

    let functions = std::fs::read_to_string(work.path().join("sources/rmc_functions.c"))
        .expect("the pure functions are rendered");
    let estimates: std::collections::BTreeSet<&str> = functions
        .lines()
        .filter_map(|line| line.strip_prefix("/* independent passes, work estimate "))
        .collect();
    assert_eq!(
        estimates.len(),
        forks,
        "{model} forked folds: {estimates:?}"
    );

    let description = std::fs::read_to_string(work.path().join("modelDescription.xml"))
        .expect("the model description is rendered");
    let serial = run(&build(work.path(), &description, false), None);
    let openmp = build(work.path(), &description, true);
    let reported: Vec<&str> = serial
        .lines()
        .filter(|line| line.starts_with("status "))
        .collect();
    assert_eq!(
        reported,
        statuses.map(|status| format!("status {status}")),
        "{model} serial"
    );
    for threads in [1, 2, 4] {
        assert_eq!(
            run(&openmp, Some(threads)),
            serial,
            "{model}, {threads} threads"
        );
    }
    rust_row(&compiled, model, rust_forks, &serial);
    functions
}

#[test]
fn independent_row_passes_fork_and_return_the_same_bits() {
    // The row fold forks; the column fold within each row pass does not.
    let functions = forks_with_the_same_bits(SOURCE, "ParallelRows", [1, 1], [0; 3]);
    assert!(functions.contains("RMC_PARALLEL_FOR(pass_fork)"));
}

/// The row sweep runs after an early `return` its enclosing loop can take, so
/// it is guarded by a flag no row pass writes.
const GUARDED: &str = r#"
model GuardedRows
  function weight
    input Real a;
    input Real b;
    output Real w;
  algorithm
    w := sqrt(a * a + b * b + 1);
  end weight;

  function sweep "Two sweeps of row updates; a vanishing pivot ends the function"
    input Real x[64];
    output Real A[64, 64];
  protected
    Real row[64];
    Real scratch[1024] "Large enough to live in the instance workspace";
  algorithm
    A := zeros(64, 64);
    for sweep in 1:2 loop
      if abs(x[sweep]) < 1e-12 then
        return;
      end if;
      for i in 1:64 loop
        row := A[i, :];
        scratch := fill(x[i] * sweep, 1024);
        for j in 1:64 loop
          row[j] := row[j] + weight(scratch[i + j], x[j]) / (i + j);
        end for;
        A[i, :] := row;
      end for;
    end for;
  end sweep;

  function summary
    input Real x[64];
    output Real total;
    output Real first;
    output Real last;
  protected
    Real A[64, 64];
  algorithm
    A := sweep(x);
    total := sum(A);
    first := A[1, 2];
    last := A[64, 63];
  end summary;

  input Real u = 1;
  Real total;
  Real first;
  Real last;
equation
  (total, first, last) = summary({u * k for k in 1:64});
end GuardedRows;
"#;

#[test]
fn a_row_fold_under_an_invariant_guard_tests_it_once_and_forks() {
    let functions = forks_with_the_same_bits(GUARDED, "GuardedRows", [1, 0], [0; 3]);
    // The guard is tested once, before the forked passes.
    let fork = functions
        .find("RMC_PARALLEL_FOR(pass_fork)")
        .expect("the row fold forks");
    let guard = functions[..fork]
        .rfind("if (fold_continue[0]) {")
        .expect("a guard tested once precedes the fork");
    assert!(
        !functions[guard..fork].contains("for ("),
        "no loop between the guard and the fork"
    );
}

/// Each row pass reads `x` at an index its own input sets. The three driver
/// calls give 1.25, 1.75 and 2.25: the first reads in range, the second
/// overruns from row 53 and the third from row 41, so at four threads the
/// failing passes fall on two of them.
const FAULTING: &str = r#"
model FaultingRows
  function weight
    input Real a;
    input Real b;
    output Real w;
  algorithm
    w := sqrt(a * a + b * b + 1);
  end weight;

  function rows "A pass whose read overruns `x` fails; the others are independent"
    input Real x[64];
    output Real A[64, 64];
  protected
    Real row[64];
    Real scratch[1024] "Large enough to live in the instance workspace";
  algorithm
    for i in 1:64 loop
      row := zeros(64);
      scratch := fill(x[integer(0.7 * x[i]) + 1], 1024);
      for j in 1:64 loop
        row[j] := weight(scratch[i + j], x[j]) / (i + j);
      end for;
      A[i, :] := row;
    end for;
  end rows;

  function summary
    input Real x[64];
    output Real total;
    output Real first;
    output Real last;
  protected
    Real A[64, 64];
  algorithm
    A := rows(x);
    total := sum(A);
    first := A[1, 2];
    last := A[64, 63];
  end summary;

  input Real u = 1;
  Real total;
  Real first;
  Real last;
equation
  (total, first, last) = summary({u * k for k in 1:64});
end FaultingRows;
"#;

#[test]
fn a_failing_forked_pass_fails_the_call_as_the_sequential_loop_does() {
    // fmi3Error (3) for the two overrunning calls, at every thread count.
    forks_with_the_same_bits(FAULTING, "FaultingRows", [1, 1], [0, 3, 3]);
}

/// Gaussian elimination with partial pivoting. Every pass of the `lower` loop
/// reads the pivot row, and only a pass below it (`lower > column`) writes its
/// own row, so the passes are independent.
const ELIMINATION: &str = r#"
model PivotedElimination
  function eliminate
    input Real a[256, 256];
    output Real s[256, 256];
  protected
    Real swapRow[256];
    Real scale;
    Integer pivot;
  algorithm
    s := a;
    for column in 1:256 loop
      pivot := column;
      for candidate in 1:256 loop
        if candidate > column and abs(s[candidate, column]) > abs(s[pivot, column]) then
          pivot := candidate;
        end if;
      end for;
      if pivot <> column then
        swapRow := s[column, :];
        s[column, :] := s[pivot, :];
        s[pivot, :] := swapRow;
      end if;
      for lower in 1:256 loop
        if lower > column then
          scale := s[lower, column] / s[column, column];
          s[lower, :] := s[lower, :] - scale * s[column, :];
        end if;
      end for;
    end for;
  end eliminate;

  function summary
    input Real u;
    output Real total;
    output Real first;
    output Real last;
  protected
    Real s[256, 256];
  algorithm
    s := eliminate({{sin(u * i + j) + (if i == j then 2 else 0) for j in 1:256} for i in 1:256});
    total := sum(s);
    first := s[1, 2];
    last := s[256, 256];
  end summary;

  input Real u = 1;
  Real total;
  Real first;
  Real last;
equation
  (total, first, last) = summary(u);
end PivotedElimination;
"#;

#[test]
fn elimination_below_the_pivot_row_forks_and_returns_the_same_bits() {
    let functions = forks_with_the_same_bits(ELIMINATION, "PivotedElimination", [1, 1], [0; 3]);
    assert!(functions.contains("RMC_PARALLEL_FOR(pass_fork)"));
}

/// `Rumoca.LinearAlgebra.solve` on twelve tiles of 32. Each pass of the
/// trailing update runs a fold over its row of tiles, updating each tile in
/// place by one window product. FMI forks that and the panel's elimination;
/// rust-ode forks the trailing update, its passes sharing the matrix's cells
/// with the fold each runs.
const TILED: &str = r#"
model TiledSolve
  function summary
    input Real u;
    output Real total;
    output Real first;
    output Real last;
  protected
    Real s[384, 1];
    Boolean accepted;
  algorithm
    (s, accepted) := Rumoca.LinearAlgebra.solve(
      {{u * sin(i * j) + (if i == j then 384 else 0) for j in 1:384} for i in 1:384},
      {{1.0} for i in 1:384});
    total := sum(s);
    first := s[1, 1];
    last := s[384, 1];
  end summary;

  input Real u = 1;
  Real total;
  Real first;
  Real last;
equation
  (total, first, last) = summary(u);
end TiledSolve;
"#;

#[test]
fn a_tiled_lu_forks_its_trailing_update_and_returns_the_same_bits() {
    forks_with_the_same_bits(TILED, "TiledSolve", [2, 1], [0; 3]);
}
