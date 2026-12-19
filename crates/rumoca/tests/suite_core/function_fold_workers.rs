//! A function loop whose passes each write their own row runs on independent
//! scalar workers (`prove_fold_workers`); a recurrence does not. The work of a
//! pass counts the body of the function it calls.

use rumoca::Compiler;
use rumoca_ir_solve::SolveTargetProfile;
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
    let forked = |min_fork_work| {
        host_forks(table, &host(min_fork_work))
            .iter()
            .map(|fork| fork.work())
            .collect::<Vec<_>>()
    };
    // A target that declares no threshold forks nothing.
    assert_eq!(forked(None), Vec::<u64>::new());
    // The row loop forks; the column loop in each row pass then does not.
    assert_eq!(forked(Some(1)), vec![outer.work()]);
    assert_eq!(forked(Some(inner.work())), vec![outer.work()]);
    // A row pass runs the column loop, so the row loop costs at least as
    // much: above its work, neither forks.
    assert_eq!(forked(Some(outer.work() + 1)), Vec::<u64>::new());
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
    let forks = host_forks(table, &host(Some(1)));
    let forks: Vec<_> = forks.iter().map(|fork| fork.passes()).collect();
    assert_eq!(forks, vec![64]);
}

/// A host target specialization that declares `min_fork_work`, or none.
fn host(min_fork_work: Option<u64>) -> SolveTargetProfile {
    let threshold = min_fork_work.map_or(String::new(), |work| format!("min_fork_work = {work}\n"));
    toml::from_str(&format!(
        "schema_version = 2\nname = \"host\"\nlayout = \"dense-host-v1\"\n\
         max_unrolled_passes = 32\nmax_unrolled_operations = 1024\n\
         admits_nested_map_frames = false\nmax_call_partition_operations = 256\n\
         local_budget_bytes = 4096\n{threshold}"
    ))
    .expect("a host specialization")
}
