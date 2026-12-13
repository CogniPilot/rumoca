//! A flat copy of an N-by-N grid, `data = {h[div(k-1,n)+1, mod(k-1,n)+1] for k
//! in 1:n*n}`, reads one element of `h` per scalar of `data`. Each of those
//! elements names `h` through its own expression, so a load keyed by the
//! expression loaded the whole grid once per element: N^4 registers, which
//! exceeded the register budget at N = 64 (#1000). A whole-input load is one
//! load per input slice, whatever expression names it, so the scalars loaded
//! stay linear in the grid's size.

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

/// Scalars every whole-input `TensorLoad` of the continuous system reads.
fn loaded_scalars(n: usize) -> usize {
    let compiled = Compiler::new()
        .model("Grid")
        .compile_str(&source(n), "Grid.mo")
        .unwrap_or_else(|error| panic!("Grid[{n}] compiles: {error:#}"));
    let solve = rumoca_sim::lower_solve_problem(&compiled.dae)
        .unwrap_or_else(|error| panic!("Grid[{n}] lowers: {error:#}"));
    [&solve.continuous.residual, &solve.continuous.implicit_rhs]
        .into_iter()
        .flat_map(|block| &block.nodes)
        .filter_map(|node| match node {
            ComputeNode::ScalarPrograms(programs) => Some(programs.programs()),
            _ => None,
        })
        .flatten()
        .flatten()
        .map(|op| match op {
            LinearOp::TensorLoad { count, .. } => *count,
            _ => 0,
        })
        .sum()
}

#[test]
fn a_gathered_grid_loads_its_source_once_per_program_not_once_per_element() {
    for n in [8, 16] {
        let cells = n * n;
        let loaded = loaded_scalars(n);
        // Two programs (residual and implicit right-hand side) each load
        // `data` (n^2 + 3) and `h` (n^2) once. Reloading `h` per element of
        // `data` is n^4 per program.
        assert!(
            loaded <= 2 * (2 * cells + 3),
            "Grid[{n}] loads {loaded} scalars, more than one load of its {cells} cells per program"
        );
    }
}
