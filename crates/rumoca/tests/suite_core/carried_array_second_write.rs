//! A compiled function whose row loop writes the loop-carried array twice (an
//! element before or after an inner loop that also updates it) must update it
//! in place, as it does with one write: no copy of the whole array per
//! iteration.
use rumoca::Compiler;
use rumoca_sim::native_expansion::record_expansion_report;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};
use rumoca_solver::SimExecutionPolicy;

const N: u64 = 20;

/// `eliminate` reduces a 20 x 20 matrix. `SINGLE` writes each row only through
/// its inner loop; `BEFORE` and `AFTER` also store the row's multiplier in
/// `LU[row, column]`, before or after that loop.
fn source(row_body: &str, result: &str) -> String {
    format!(
        "model M
  function eliminate
    input Real A[:, size(A, 1)];
    output Real LU[size(A, 1), size(A, 1)];
  protected
    Integer n = size(A, 1);
    Real factor;
  algorithm
    LU := A;
    for column in 1:n loop
      for row in column + 1:n loop
        {row_body}
      end for;
    end for;
  end eliminate;
  function work
    input Integer n;
    input Real t;
    output Real s;
  protected
    Real A[n, n];
    Real LU[n, n];
    Real upper;
    Real whole;
  algorithm
    for i in 1:n loop
      for j in 1:n loop
        A[i, j] := if i == j then 4.0 + t + i * 1.0e-3 else 1.0 / (1.0 + abs(i - j));
      end for;
    end for;
    LU := eliminate(A);
    upper := 0.0;
    whole := 0.0;
    for i in 1:n loop
      for j in 1:n loop
        whole := whole + LU[i, j] * (i * n + j);
        if j >= i then
          upper := upper + LU[i, j] * (i * n + j);
        end if;
      end for;
    end for;
    s := {result};
  end work;
  Real s = work(20, time);
end M;
"
    )
}

const SINGLE: &str = "factor := LU[row, column] / LU[column, column];
        for j in 1:n loop
          if j > column then
            LU[row, j] := LU[row, j] - factor * LU[column, j];
          end if;
        end for;";
const BEFORE: &str = "LU[row, column] := LU[row, column] / LU[column, column];
        for j in 1:n loop
          if j > column then
            LU[row, j] := LU[row, j] - LU[row, column] * LU[column, j];
          end if;
        end for;";
const AFTER: &str = "factor := LU[row, column] / LU[column, column];
        for j in 1:n loop
          if j > column then
            LU[row, j] := LU[row, j] - factor * LU[column, j];
          end if;
        end for;
        LU[row, column] := factor;";

/// The initial value of `s`.
fn initial_s(result: &rumoca_sim::SimResult) -> f64 {
    result
        .names
        .iter()
        .position(|name| name == "s")
        .map(|index| result.data[index][0])
        .expect("s is recorded")
}

/// Compile the function with `work` returning `result`; return the largest
/// copy of the carried array it makes inside a loop, and its value, which the
/// Solve-IR interpreter must reproduce exactly. The row guard is false for
/// every row <= column, so both arms of the row conditional run.
fn compiled(row_body: &str, result: &str) -> (u64, f64) {
    let compiled = Compiler::new()
        .model("M")
        .compile_str(&source(row_body, result), "M.mo")
        .unwrap_or_else(|error| panic!("compiles: {error:?}"));
    let options = SimOptions {
        t_end: 0.01,
        dt: Some(0.01),
        ..SimOptions::default()
    };
    let (run, report) =
        record_expansion_report(|| simulate_dae_with_diagnostics(&compiled.dae, &options));
    let run = run.unwrap_or_else(|error| panic!("simulates: {error}"));
    assert_eq!(
        report.issued_carry_disagreements, 0,
        "every issued in-place carry is placed in place"
    );
    assert_eq!(
        report.issued_carry_off_path, 0,
        "every fold with an issued in-place carry runs in place"
    );
    let largest = report
        .entries
        .iter()
        .flat_map(|entry| &entry.copies)
        .filter(|copy| !copy.loop_bounds.is_empty())
        .map(|copy| copy.cells)
        .max()
        .unwrap_or(0);
    let value = initial_s(&run);
    let interpreted = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            execution_policy: SimExecutionPolicy::Interpreter,
            ..options
        },
    )
    .unwrap_or_else(|error| panic!("interprets: {error}"));
    assert_eq!(
        value,
        initial_s(&interpreted),
        "compiled and interpreted values agree"
    );
    (largest, value)
}

/// What `work` returns for the copy check: the last pivot plus the multiplier
/// stored below the diagonal.
const BOTH: &str = "LU[n, n] + LU[n, 1]";

#[test]
fn a_second_write_to_the_carried_array_keeps_the_update_in_place() {
    let (single, _) = compiled(SINGLE, BOTH);
    assert!(
        single < N * N,
        "the one-write form copies {single} cells in a loop"
    );
    for (name, body) in [("before", BEFORE), ("after", AFTER)] {
        let (copied, _) = compiled(body, BOTH);
        assert!(
            copied < N * N,
            "a second write {name} the inner loop copies the whole array ({copied} cells) in a loop"
        );
    }
    // Exact checksums, each entry weighted by its position: every form
    // leaves the same upper triangle (the eliminated rows), and both
    // placements of the multiplier leave the same whole matrix.
    let (_, upper) = compiled(SINGLE, "upper");
    for body in [BEFORE, AFTER] {
        assert_eq!(compiled(body, "upper").1, upper, "the upper triangle");
    }
    assert_eq!(
        compiled(BEFORE, "whole").1,
        compiled(AFTER, "whole").1,
        "the whole factored matrix"
    );
}
