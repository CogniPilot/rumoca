//! The stored-Jacobian proof over a compiled model: the rows of
//! `aic * g = rhs`, with `aic` a solved algebraic matrix and `g` two columns
//! solved as two blocks, have every Jacobian entry stored at a coordinate of
//! `aic`, the same matrix for both blocks.

use rumoca::Compiler;
use rumoca_eval_solve::{
    PreparedScalarProgramBlock, StoredEntry, StoredSource, stored_y_gradients,
    to_scalar_program_block,
};
use rumoca_ir_solve::ScalarSlot;
use rumoca_sim::{SimOptions, lower_dae_for_simulation};

const SOURCE: &str = r#"
model StoredMatrix
  parameter Real p[3] = {1, 2, 3};
  Real aic[3, 3];
  Real g[3, 2];
  Real rhs[3, 2];
equation
  for i in 1:3 loop
    for j in 1:3 loop
      aic[i, j] = 1 / (1 + p[i] * p[j] + time) + (if i == j then 3 else 0);
    end for;
    rhs[i, 1] = p[i] * time;
    rhs[i, 2] = -p[i];
  end for;
  aic * g = rhs;
end StoredMatrix;
"#;

fn y_index(slot: Option<ScalarSlot>) -> usize {
    match slot {
        Some(ScalarSlot::Y { index, .. }) => index,
        other => panic!("not a solver coordinate: {other:?}"),
    }
}

#[test]
fn a_matrix_solve_reads_its_jacobian_from_the_stored_matrix() {
    let compiled = Compiler::new()
        .model("StoredMatrix")
        .compile_str(SOURCE, "StoredMatrix.mo")
        .expect("compiles");
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).expect("lowers");
    let problem = &model.problem;
    let aic = y_index(problem.layout.binding("aic"));
    let g = y_index(problem.layout.binding("g"));
    let implicit = PreparedScalarProgramBlock::new(
        to_scalar_program_block(&problem.continuous.implicit_rhs).expect("scalarizes"),
    )
    .expect("prepares");
    let blocks: Vec<_> = problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .iter()
        .filter(|block| block.y_indices.iter().any(|&y| (g..g + 6).contains(&y)))
        .collect();
    assert_eq!(blocks.len(), 2, "one block per column of g: {blocks:?}");

    // Each block's Jacobian in its own coordinates: rows in block order,
    // columns as positions of the block's unknowns.
    let local = |block: &rumoca_ir_solve::AlgebraicProjectionBlock| {
        block
            .rows
            .iter()
            .map(|&row| {
                let (program, offset) = implicit.row_output_position(row).expect("row view");
                let ops = implicit.block().program(program).expect("program");
                let entries: Vec<StoredEntry> = stored_y_gradients(ops, &block.y_indices)
                    .expect("modelled vocabulary")[offset]
                    .clone()
                    .expect("proved");
                entries
                    .into_iter()
                    .map(|entry| {
                        let column = block
                            .y_indices
                            .iter()
                            .position(|&y| y == entry.column)
                            .expect("an unknown of the block");
                        (column, entry.source, entry.negated)
                    })
                    .collect::<Vec<_>>()
            })
            .collect::<Vec<_>>()
    };
    let first = local(blocks[0]);
    assert_eq!(
        first,
        local(blocks[1]),
        "both columns factor the same matrix"
    );
    assert_eq!(first.len(), 3);
    for row in &first {
        assert_eq!(row.len(), 3, "a dense matrix row: {row:?}");
        for &(_, source, negated) in row {
            assert!(!negated);
            match source {
                StoredSource::Y(index) => assert!((aic..aic + 9).contains(&index), "{index}"),
                other => panic!("an entry of aic, not {other:?}"),
            }
        }
    }
}

/// The rendered c-ode reads both blocks' Jacobians from `aic` and its refresh
/// solves `aic * g = rhs`: the residual of the refreshed `g`, formed in the
/// driver, is at rounding level.
#[test]
fn the_rendered_c_ode_reads_the_stored_matrix_and_solves() {
    let compiled = Compiler::new()
        .model("StoredMatrix")
        .compile_str(SOURCE, "StoredMatrix.mo")
        .expect("compiles");
    let files = rumoca::render_target_files(&compiled, "StoredMatrix", "c-ode", None)
        .unwrap_or_else(|error| panic!("c-ode renders: {error:#}"));
    let work = tempfile::tempdir().expect("work directory");
    let mut units = Vec::new();
    let mut header = None;
    for file in &files {
        let path = work.path().join(&file.path);
        std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
        std::fs::write(&path, &file.content).unwrap();
        if file.path.ends_with(".c") {
            assert!(
                file.content.contains("if (RMC_BS(b, stored)) {"),
                "the projection reads a stored Jacobian"
            );
            // The two columns' blocks keep one factorization: an instance
            // resets one retained key.
            let resets = file
                .content
                .split("{ m->rmc_keep_s[")
                .nth(1)
                .and_then(|rest| rest.split('}').next())
                .expect("a retained-key reset");
            assert_eq!(
                resets.matches("rmc_keep_s[").count(),
                0,
                "one retained key, reset once: {resets}"
            );
            units.push(path);
        } else if file.path.ends_with("_ode.h") {
            header = Some(path);
        }
    }
    let header = header.expect("rendered c-ode header");
    let input = work.path().join("solve.c");
    let binary = work.path().join("solve");
    std::fs::write(&input, SOLVE_DRIVER).unwrap();
    let compilation = std::process::Command::new("cc")
        .args([
            "-std=c11",
            "-ffp-contract=off",
            "-Wall",
            "-Wextra",
            "-Werror",
        ])
        .arg(format!(
            "-I{}",
            header.parent().expect("header directory").display()
        ))
        .arg(&input)
        .args(&units)
        .args(["-lm", "-o"])
        .arg(&binary)
        .output()
        .expect("run cc");
    assert!(
        compilation.status.success(),
        "{}",
        String::from_utf8_lossy(&compilation.stderr)
    );
    let run = std::process::Command::new(&binary)
        .output()
        .expect("run the driver");
    assert!(run.status.success(), "{run:?}");
    let stdout = String::from_utf8_lossy(&run.stdout);
    let residual: f64 = stdout
        .trim()
        .strip_prefix("residual ")
        .and_then(|value| value.parse().ok())
        .unwrap_or_else(|| panic!("a residual line: {stdout}"));
    assert!(residual < 1e-14, "max |aic * g - rhs| = {residual}");
}

/// Refreshes at t = 0.5 from the declared defaults and prints the largest
/// residual of `aic * g = rhs` over both columns.
const SOLVE_DRIVER: &str = r#"
#include <math.h>
#include <stdio.h>
#include <string.h>
#include "StoredMatrix_ode.h"
int main(void) {
    double p[RUMOCA_STOREDMATRIX_P_LEN], y[RUMOCA_STOREDMATRIX_Y_LEN] = {0};
    memcpy(p, StoredMatrix_default_p, sizeof p);
    if (StoredMatrix_init_params(p) != 0 || StoredMatrix_refresh_algebraics(0.5, y, p) != 0) {
        return 2;
    }
    int aic = StoredMatrix_y_slot("aic"), g = StoredMatrix_y_slot("g"), rhs = StoredMatrix_y_slot("rhs");
    if (aic < 0 || g < 0 || rhs < 0) {
        return 3;
    }
    double worst = 0.0;
    for (int i = 0; i < 3; ++i) {
        for (int k = 0; k < 2; ++k) {
            double sum = -y[rhs + 2 * i + k];
            for (int j = 0; j < 3; ++j) {
                sum += y[aic + 3 * i + j] * y[g + 2 * j + k];
            }
            worst = fmax(worst, fabs(sum));
        }
    }
    printf("residual %.17g\n", worst);
    return 0;
}
"#;
