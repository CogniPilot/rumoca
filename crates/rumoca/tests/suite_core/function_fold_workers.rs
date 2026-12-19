//! A function loop whose passes each write their own row runs on independent
//! scalar workers (`prove_fold_workers`); a recurrence does not. The work of a
//! pass counts the body of the function it calls.

use rumoca::Compiler;
use rumoca_ir_solve::{SolveForkCarries, SolveHostForks, SolveSerialFold, SolveTargetProfile};
use rumoca_phase_solve::map_workers::{SolveMapCompletion, host_forks, prove_fold_workers};

const SOURCE: &str = r#"
package FoldWorkers
  function weight
    input Real a;
    input Real b;
    output Real w;
  algorithm
    w := sqrt(a * a + b * b + 1);
  end weight;

  function rows "Each pass builds its row in a fresh local vector and writes it once"
    input Real x[4];
    output Real A[4, 4];
  protected
    Real row[4];
  algorithm
    for i in 1:4 loop
      row := zeros(4);
      for j in 1:4 loop
        row[j] := weight(x[i], x[j]);
      end for;
      row[i] := 0;
      A[i, :] := row;
    end for;
  end rows;

  function prefix "Each pass reads the previous pass's element"
    input Real x[4];
    output Real s[4];
  algorithm
    s[1] := x[1];
    for i in 2:4 loop
      s[i] := s[i - 1] + x[i];
    end for;
  end prefix;

  function gather "Each pass reads an element its runtime index selects"
    input Real x[4];
    input Integer index[4];
    output Real y[4];
  protected
    Real picked;
  algorithm
    for i in 1:4 loop
      picked := x[index[i]];
      y[i] := picked * picked + i;
    end for;
  end gather;

  function grid "A loop over two binders whose every pass builds a row"
    input Real x[64];
    output Real A[2, 2, 64];
  protected
    Real row[64];
  algorithm
    for i in 1:2 loop
      for k in 1:2 loop
        row := zeros(64);
        for j in 1:64 loop
          row[j] := weight(x[i] * k, x[j]);
        end for;
        A[i, k, :] := row;
      end for;
    end for;
  end grid;

  function eliminate "Each pass below the pivot subtracts a multiple of the pivot row from its own row"
    input Real A0[8, 8];
    input Integer column;
    output Real A[8, 8];
  protected
    Real scale;
  algorithm
    A := A0;
    for lower in 1:8 loop
      if lower > column then
        scale := A[lower, column] / A[column, column];
        A[lower, :] := A[lower, :] - scale * A[column, :];
      end if;
    end for;
  end eliminate;

  function flags "Each pass below the pivot subtracts the pivot row from its own Integer row"
    input Integer F0[8, 8];
    input Integer column;
    output Integer F[8, 8];
  algorithm
    F := F0;
    for lower in 1:8 loop
      if lower > column then
        F[lower, :] := F[lower, :] - F[column, :];
      end if;
    end for;
  end flags;

  model Flags
    input Real u = 1;
    Integer F[8, 8] = flags({{integer(u) * i + j for j in 1:8} for i in 1:8}, 1);
  end Flags;

  model Eliminate
    input Real u = 1;
    Real A[8, 8] = eliminate({{u * i + j + (if i == j then 8 else 0) for j in 1:8} for i in 1:8}, 1);
  end Eliminate;

  model Grid
    input Real u = 1;
    Real A[2, 2, 64] = grid({u * j for j in 1:64});
  end Grid;

  model Gather
    input Real u = 1;
    parameter Integer index[4] = {4, 3, 2, 1};
    Real y[4] = gather({u, 2 * u, 3, 4}, index);
  end Gather;

  model Rows
    input Real u = 1;
    Real A[4, 4] = rows({u, 2 * u, 3, 4});
  end Rows;

  model Prefix
    input Real u = 1;
    Real s[4] = prefix({u, 2 * u, 3, 4});
  end Prefix;
end FoldWorkers;
"#;

fn compiled(model: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "FoldWorkers.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
}

fn lowered(compiled: &rumoca::CompilationResult) -> rumoca_phase_solve::LoweredSolveModel<'_> {
    rumoca_phase_solve::lower_solve_model(&compiled.dae, &Default::default(), |_| {})
        .expect("the model lowers")
}

#[test]
fn a_loop_writing_its_own_rows_runs_on_independent_workers() {
    let compiled = compiled("FoldWorkers.Rows");
    let lowered = lowered(&compiled);
    let table = &lowered.model().pure_calls;
    let proofs = prove_fold_workers(table, &SolveTargetProfile::current_dense_host());
    // The row loop over i and the column loop over j inside it.
    let summary = census(&proofs);
    let [inner, outer] = sorted(&proofs)[..] else {
        panic!("both loops are proven: {summary}");
    };
    assert_eq!((inner.passes(), outer.passes()), (4, 4));
    // The column loop's element subscripts are proven inside their extents,
    // so none of its passes can fail. The row write A[i, :] is a view whose
    // index the fault flow checks at run time, so a failing row pass reports
    // in pass order after the join.
    assert_eq!(inner.completion(), SolveMapCompletion::Infallible);
    assert_eq!(outer.completion(), SolveMapCompletion::OrderedFault);
    // A column pass calls `weight`, whose body (two products, two sums, a
    // square root) counts in the estimate, and a row pass runs four columns.
    assert!(inner.work() >= 4 * 5, "{summary}");
    assert!(outer.work() >= 4 * inner.work(), "{summary}");
    // The column fold runs within each row pass, on that pass's worker.
    assert_eq!((inner.nested(), outer.nested()), (true, false));
}

#[test]
fn a_gather_through_a_runtime_index_completes_in_pass_order() {
    let compiled = compiled("FoldWorkers.Gather");
    let lowered = lowered(&compiled);
    let proofs = prove_fold_workers(
        &lowered.model().pure_calls,
        &SolveTargetProfile::current_dense_host(),
    );
    let summary = census(&proofs);
    let [gather] = sorted(&proofs)[..] else {
        panic!("the gather is proven: {summary}");
    };
    // x[index[i]] can fail at any pass; the lowest failing pass reports.
    assert_eq!(gather.completion(), SolveMapCompletion::OrderedFault);
    assert!(!gather.nested());
}

fn sorted<'a, 'table>(
    proofs: &'a [rumoca_phase_solve::map_workers::SolveFoldWorkers<'table>],
) -> Vec<&'a rumoca_phase_solve::map_workers::SolveFoldWorkers<'table>> {
    let mut sorted = proofs.iter().collect::<Vec<_>>();
    sorted.sort_by_key(|proof| proof.work());
    sorted
}

fn census(proofs: &[rumoca_phase_solve::map_workers::SolveFoldWorkers<'_>]) -> String {
    format!(
        "{:?}",
        proofs
            .iter()
            .map(|proof| (proof.passes(), proof.work(), proof.completion()))
            .collect::<Vec<_>>()
    )
}

#[test]
fn a_recurrence_does_not_run_on_independent_workers() {
    let compiled = compiled("FoldWorkers.Prefix");
    let lowered = lowered(&compiled);
    let proofs = prove_fold_workers(
        &lowered.model().pure_calls,
        &SolveTargetProfile::current_dense_host(),
    );
    assert!(
        proofs.is_empty(),
        "{:?}",
        proofs
            .iter()
            .map(|proof| (proof.passes(), proof.work()))
            .collect::<Vec<_>>()
    );
}

#[test]
fn a_host_target_forks_the_outermost_fold_whose_work_reaches_its_threshold() {
    let compiled = compiled("FoldWorkers.Rows");
    let lowered = lowered(&compiled);
    let table = &lowered.model().pure_calls;
    let proofs = prove_fold_workers(table, &SolveTargetProfile::current_dense_host());
    let summary = census(&proofs);
    let [inner, outer] = sorted(&proofs)[..] else {
        panic!("both loops are proven: {summary}");
    };
    let forked = |min_work| {
        host_forks(table, &host(min_work))
            .iter()
            .map(|fork| fork.work())
            .collect::<Vec<_>>()
    };
    // The row loop forks; the column loop in each row pass then does not.
    assert_eq!(forked(1), vec![outer.work()]);
    assert_eq!(forked(inner.work()), vec![outer.work()]);
    // A row pass runs the column loop, so the row loop costs at least as
    // much: above its work, neither forks.
    assert_eq!(forked(outer.work() + 1), Vec::<u64>::new());
}

#[test]
fn a_fold_that_cannot_fork_leaves_the_fold_in_its_pass_free_to() {
    let compiled = compiled("FoldWorkers.Grid");
    let lowered = lowered(&compiled);
    let table = &lowered.model().pure_calls;
    let proofs = prove_fold_workers(table, &SolveTargetProfile::current_dense_host());
    let summary = census(&proofs);
    let passes: Vec<_> = sorted(&proofs).iter().map(|proof| proof.passes()).collect();
    // The row loop over (i, k) and the column loop within each of its passes.
    assert_eq!(passes, vec![64, 4], "{summary}");
    // The row loop has two binders, so it is not printed as one forked loop;
    // the column loop within it forks instead.
    let forks = host_forks(table, &host(1));
    let forks: Vec<_> = forks.iter().map(|fork| fork.passes()).collect();
    assert_eq!(forks, vec![64]);
}

/// A host target that forks the proven folds whose work reaches `min_work`.
fn host(min_work: u64) -> SolveHostForks {
    SolveHostForks::new(min_work).expect("a positive threshold")
}

/// `[host_forks]` decodes with a positive `min_work` and nothing else.
#[test]
fn a_host_fork_threshold_is_positive_and_alone() {
    let decode = |text: &str| toml::from_str::<SolveHostForks>(text);
    assert_eq!(decode("min_work = 16384").unwrap().min_work(), 16384);
    assert!(decode("min_work = 0").is_err());
    assert!(decode("min_work = 1\nmax_threads = 4").is_err());
    assert!(SolveHostForks::new(0).is_err());
}

/// Where the passes of each fold Solve forks leave their carries, by model.
fn fork_shapes(model: &str) -> Vec<Result<SolveForkCarries, SolveSerialFold>> {
    fork_shapes_of(&compiled(model))
}

/// Where the passes of each fold Solve forks leave their carries.
fn fork_shapes_of(
    compiled: &rumoca::CompilationResult,
) -> Vec<Result<SolveForkCarries, SolveSerialFold>> {
    let lowered = lowered(compiled);
    host_forks(&lowered.model().pure_calls, &host(1))
        .iter()
        .map(|fork| {
            let (_, program, index) = fork.site();
            program.fork_carries(index)
        })
        .collect()
}

/// Each shape as its issued JSON, the form a template reads.
fn shape_views(model: &str) -> Vec<serde_json::Value> {
    fork_shapes(model)
        .into_iter()
        .map(|shape| serde_json::to_value(shape.expect("a fork shape")).expect("JSON"))
        .collect()
}

/// Where each proven fold's passes leave their carries (`fork_carries`). A
/// pass that writes one contiguous row returns it as a span. A pass that
/// edits its carry in place, by one element or along a guarded row update,
/// shares the carry's cells: the load of the carry and the registers on its
/// in-place trace, with the cells of each arm the carry passes into.
#[test]
fn a_forked_fold_states_where_its_passes_leave_their_carries() {
    assert_eq!(
        shape_views("FoldWorkers.Rows"),
        [serde_json::json!({ "kind": "contiguous_span_writes" })]
    );
    assert_eq!(
        shape_views("FoldWorkers.Gather"),
        [serde_json::json!({
            "kind": "in_place_traces",
            "cells": { "registers": [2, 10], "slots": [4], "arms": {}, "folds": {} },
        })]
    );
    // The carry's load (1) and the conditional's result (4) hold its cells;
    // in the arm that updates the row, so do the arm's load and the update
    // (10), and in the other arm only the load it returns.
    assert_eq!(
        shape_views("FoldWorkers.Eliminate"),
        [serde_json::json!({
            "kind": "in_place_traces",
            "cells": {
                "registers": [1, 4],
                "slots": [3],
                "arms": { "4": [
                    { "registers": [1, 10], "slots": [3], "arms": {}, "folds": {} },
                    { "registers": [1], "slots": [3], "arms": {}, "folds": {} },
                ] },
                "folds": {},
            },
        })]
    );
}

/// A proven fold whose carry fits no shape has a reason a target prints
/// beside its loop. Here each pass edits its row of the carry in place, as in
/// `Eliminate`, but the carry is an Integer array, and passes share only
/// binary64 cells.
#[test]
fn a_forked_fold_without_a_shape_states_why() {
    let shapes = fork_shapes("FoldWorkers.Flags");
    assert_eq!(shapes, [Err(SolveSerialFold::NoCarryShape { carry: 0 })]);
    assert_eq!(
        shapes[0].as_ref().unwrap_err().to_string(),
        "carry 0 is neither one contiguous span write nor a binary64 array edited in place \
         along a checked trace"
    );
}

/// `Rumoca.LinearAlgebra.solve` on four tiles of 32: blocked LU whose
/// trailing update runs, in each pass of its row-of-tiles fold, a fold over
/// the row's tiles that updates each tile by one window product.
const TILED: &str = r#"
model Tiled
  function solveColumn
    input Real u;
    output Real x[128];
  protected
    Real s[128, 1];
    Boolean accepted;
  algorithm
    (s, accepted) := Rumoca.LinearAlgebra.solve(
      {{u * sin(i * j) + (if i == j then 128 else 0) for j in 1:128} for i in 1:128},
      {{1.0} for i in 1:128});
    x := s[:, 1];
  end solveColumn;
  input Real u = 1;
  Real x[128] = solveColumn(u);
end Tiled;
"#;

/// A pass of the trailing update runs a fold over its row of tiles that
/// carries the matrix, so the pass's cells pass into that fold: its
/// destination (13) keeps them, its transition updates each tile in place
/// behind the guard that skips the pivot tile, and its early exit only reads
/// them. The panel's row elimination shares its cells as `Eliminate` does.
#[test]
fn a_pass_shares_its_cells_with_a_fold_it_runs() {
    let compiled = Compiler::new()
        .model("Tiled")
        .numerics(true)
        .compile_str(TILED, "Tiled.mo")
        .unwrap_or_else(|error| panic!("Tiled compiles: {error:?}"));
    let shapes: Vec<_> = fork_shapes_of(&compiled)
        .into_iter()
        .map(|shape| serde_json::to_value(shape.expect("a fork shape")).expect("JSON"))
        .collect();
    let guarded_update = |load: usize, update: usize, slot: usize| {
        [
            serde_json::json!({ "registers": [load, update], "slots": [slot], "arms": {}, "folds": {} }),
            serde_json::json!({ "registers": [load], "slots": [slot], "arms": {}, "folds": {} }),
        ]
    };
    assert_eq!(
        shapes,
        [
            serde_json::json!({
                "kind": "in_place_traces",
                "cells": {
                    "registers": [5, 13],
                    "slots": [7],
                    "arms": { "13": guarded_update(2, 14, 5) },
                    "folds": {},
                },
            }),
            serde_json::json!({
                "kind": "in_place_traces",
                "cells": {
                    "registers": [4, 13],
                    "slots": [6],
                    "arms": {},
                    "folds": { "13": [
                        {
                            "registers": [5, 13],
                            "slots": [7],
                            "arms": { "13": guarded_update(1, 20, 5) },
                            "folds": {},
                        },
                        { "registers": [5], "slots": [], "arms": {}, "folds": {} },
                    ] },
                },
            }),
        ]
    );
}
