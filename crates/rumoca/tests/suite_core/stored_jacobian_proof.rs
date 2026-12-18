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
