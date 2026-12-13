//! A flat copy of an N-by-N grid, `data = {h[div(k-1,n)+1, mod(k-1,n)+1] for k
//! in 1:n*n}`, reads one element of `h` per scalar of `data`. Each of those
//! elements names `h` through its own expression, so a load keyed by the
//! expression loaded the whole grid once per element: N^4 registers, which
//! exceeded the register budget at N = 64 (#1000). A whole-input load is one
//! load per input slice, whatever expression names it, so the scalars loaded
//! stay linear in the grid's size. Each element's index is exact at its point
//! of the comprehension, so it is selected at translation time.

use rumoca::Compiler;
use rumoca_ir_solve::{ComputeNode, LinearOp};

fn source(n: usize) -> String {
    format!(
        r#"
model Grid
  constant Integer n = {n};
  Real h[n, n](each start = 0, each fixed = true);
  Real data[3 + n*n];
equation
  for i in 1:n loop
    for j in 1:n loop
      der(h[i, j]) = -h[i, j] + i + j;
    end for;
  end for;
  data = cat(1, {{time, 2*time, 3*time}}, {{h[div(k-1, n)+1, mod(k-1, n)+1] for k in 1:n*n}});
end Grid;
"#
    )
}

/// The operations of the continuous system's two programs (residual and
/// implicit right-hand side).
fn continuous_ops(name: &str, source: &str) -> Result<Vec<LinearOp>, String> {
    let compiled = Compiler::new()
        .model(name)
        .compile_str(source, &format!("{name}.mo"))
        .map_err(|error| format!("{name} compiles: {error:#}"))?;
    let solve = rumoca_sim::lower_solve_problem(&compiled.dae)
        .map_err(|error| format!("{name} lowers: {error:#}"))?;
    Ok([&solve.continuous.residual, &solve.continuous.implicit_rhs]
        .into_iter()
        .flat_map(|block| &block.nodes)
        .filter_map(|node| match node {
            ComputeNode::ScalarPrograms(programs) => Some(programs.programs()),
            _ => None,
        })
        .flatten()
        .flatten()
        .cloned()
        .collect())
}

#[test]
fn a_gathered_grid_loads_its_source_once_per_program_not_once_per_element() -> Result<(), String> {
    for n in [8, 16] {
        let cells = n * n;
        let loaded: usize = continuous_ops("Grid", &source(n))?
            .iter()
            .map(|op| match op {
                LinearOp::TensorLoad { count, .. } => *count,
                _ => 0,
            })
            .sum();
        // Two programs (residual and implicit right-hand side) each load
        // `data` (n^2 + 3) and `h` (n^2) once. Reloading `h` per element of
        // `data` is n^4 per program.
        assert!(
            loaded <= 2 * (2 * cells + 3),
            "Grid[{n}] loads {loaded} scalars, more than one load of its {cells} cells per program"
        );
    }
    Ok(())
}

/// The gathered index `div(k-1, n)+1, mod(k-1, n)+1` is exact at each point of
/// the comprehension, so every element of `data` reads its own cell of `h`
/// directly: no call computes the index at run time and no element of `h` is
/// read through a runtime index. The program is then a few operations per
/// cell.
#[test]
fn a_gathered_grid_selects_each_cell_at_translation_time() -> Result<(), String> {
    for n in [8, 16] {
        let ops = continuous_ops("Grid", &source(n))?;
        let calls = ops
            .iter()
            .filter(|op| matches!(op, LinearOp::PureCall { .. }))
            .count();
        let runtime_reads = ops
            .iter()
            .filter(|op| matches!(op, LinearOp::LoadIndexedRegister { .. }))
            .count();
        let cells = n * n;
        assert_eq!(
            (calls, runtime_reads),
            (0, 0),
            "Grid[{n}]: {} operations",
            ops.len()
        );
        assert!(
            ops.len() <= 2 * 4 * (cells + 3),
            "Grid[{n}]: {} operations for {cells} cells",
            ops.len()
        );
    }
    Ok(())
}

/// An index whose quotient reads a tunable parameter has no value at
/// translation time (a setter may replace the binding), so it is not selected
/// there: it stays a runtime read, and the model still lowers.
#[test]
fn a_quotient_over_a_tunable_parameter_stays_a_runtime_read() -> Result<(), String> {
    let source = r#"
model TunableStride
  constant Integer n = 4;
  parameter Integer m = 2;
  Real h[n](each start = 0, each fixed = true);
  Real data[n];
equation
  der(h) = {1, 2, 3, 4};
  data = {h[div(k - 1, m) + 1] for k in 1:n};
end TunableStride;
"#;
    let runtime_reads = continuous_ops("TunableStride", source)?
        .iter()
        .filter(|op| matches!(op, LinearOp::LoadIndexedRegister { .. }))
        .count();
    assert!(
        runtime_reads > 0,
        "the tunable-stride index stays a runtime read"
    );
    Ok(())
}
