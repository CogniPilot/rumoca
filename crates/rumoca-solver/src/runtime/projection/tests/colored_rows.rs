use std::cell::RefCell;

use rumoca_core::{SourceId, Span};

use super::*;

struct ColoredRows {
    plan: solve::AlgebraicProjectionPlan,
    structure: solve::ColoredJacobianStructure,
    selected_calls: RefCell<Vec<usize>>,
    full_calls: Cell<usize>,
    missing_row: Option<usize>,
    failing_row: Option<usize>,
    reverse_row: Option<usize>,
    vanishing_row: Option<usize>,
}

impl ColoredRows {
    fn new() -> Self {
        let provenance = solve::PatternProvenance::derived(
            solve::PatternDerivation::DependencyPropagation,
            Span::from_offsets(SourceId::from_source_name("colored_rows.mo"), 1, 2),
        )
        .unwrap();
        let pattern = solve::StructuralPattern::from_row_dependencies(
            3,
            3,
            &[vec![0, 1], vec![2], vec![1]],
            provenance,
        )
        .unwrap();
        Self {
            plan: solve::AlgebraicProjectionPlan {
                blocks: (vec![solve::AlgebraicProjectionBlock {
                    rows: vec![4, 1, 3],
                    y_indices: vec![2, 0, 1],
                    tearing: None,
                    alternate_charts: Vec::new(),
                }])
                .into(),
            },
            structure: solve::ColoredJacobianStructure::derived(pattern),
            selected_calls: RefCell::new(Vec::new()),
            full_calls: Cell::new(0),
            missing_row: None,
            failing_row: None,
            reverse_row: None,
            vanishing_row: None,
        }
    }

    fn jvp(row: usize, seed: &[f64]) -> f64 {
        match row {
            4 => 2.0 * seed[2] + 3.0 * seed[0] + 11.0 * seed[3],
            1 => 5.0 * seed[1] + 13.0 * seed[4],
            3 => 7.0 * seed[0],
            _ => panic!("unrelated row {row} must not be selected"),
        }
    }

    fn jacobian(&self) -> Result<DenseMatrix, RuntimeSolveError> {
        let block = &self.plan.blocks.scalar_blocks()[0];
        initial::algebraic_block_jacobian(
            self,
            (&[0.0; 5], &[11.0], 0.0),
            block,
            Some(&self.structure),
            None,
        )
        .map(|(jacobian, _)| jacobian.as_dense().into_owned())
    }
}

impl ImplicitProjectionModel for ColoredRows {
    fn eval_residual(
        &self,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        _out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        panic!("Jacobian construction must not evaluate primal residuals")
    }

    fn eval_jacobian_v(
        &self,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.full_calls.set(self.full_calls.get() + 1);
        out.fill(f64::NAN);
        for row in [4, 1, 3] {
            out[row] = Self::jvp(row, seed);
        }
        Ok(())
    }

    fn eval_implicit_jacobian_v_row(
        &self,
        row: usize,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        seed: &[f64],
    ) -> Result<Option<f64>, RuntimeSolveError> {
        assert_eq!(seed.len(), 6);
        assert_eq!(seed[5], 0.0, "projection must leave parameter seeds zero");
        self.selected_calls.borrow_mut().push(row);
        if self.failing_row == Some(row) {
            return Err(RuntimeSolveError::solve_ir("selected row failed"));
        }
        if self.vanishing_row == Some(row) {
            return Ok(Some(0.0));
        }
        Ok((self.missing_row != Some(row)).then(|| Self::jvp(row, seed)))
    }

    fn eval_implicit_jacobian_row(
        &self,
        row: usize,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        gradient: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        if self.reverse_row != Some(row) {
            return Ok(false);
        }
        assert_eq!(row, 3);
        gradient.fill(0.0);
        gradient[0] = 7.0;
        Ok(true)
    }

    fn implicit_target(&self, _row: usize) -> Option<solve::ScalarSlot> {
        None
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }

    fn algebraic_projection_block_structure(
        &self,
        _index: usize,
    ) -> Option<&solve::ColoredJacobianStructure> {
        Some(&self.structure)
    }
}

fn expected_jacobian() -> DenseMatrix {
    DenseMatrix::from_row_slice(3, 3, &[2.0, 3.0, 0.0, 0.0, 0.0, 5.0, 0.0, 7.0, 0.0])
}

#[test]
fn settled_initial_colors_and_unit_seeds_agree_in_the_block_layout() {
    let model = ColoredRows::new();
    let block = &model.plan.blocks.scalar_blocks()[0];
    for (structure, expected_calls) in [(None, 3), (Some(&model.structure), 2)] {
        let directions = InitialDirections::for_block(block, structure);
        let mut calls = 0;
        let mut matrix = DenseMatrix::zeros(3, 3);
        directions
            .evaluate(
                (5, 5),
                |seed, out| {
                    calls += 1;
                    for &row in &block.rows {
                        out[row] = ColoredRows::jvp(row, seed);
                    }
                    Ok(())
                },
                &mut |product, out| {
                    directions.for_each_entry(product, |row, column| {
                        matrix[(row, column)] = out[block.rows[row]];
                        Ok(())
                    })
                },
            )
            .unwrap();
        assert_eq!(calls, expected_calls);
        assert_eq!(matrix, expected_jacobian());
    }
}

#[test]
fn arbitrary_sensitivity_columns_keep_request_order_and_repetitions() {
    let directions = InitialDirections::units(&[4, 1, 4]);
    let mut products = Vec::new();
    directions
        .evaluate(
            (5, 1),
            |seed, out| {
                out[0] = ColoredRows::jvp(1, seed);
                Ok(())
            },
            &mut |index, out| {
                products.push((index, out[0]));
                Ok(())
            },
        )
        .unwrap();
    assert_eq!(products, [(0, 13.0), (1, 5.0), (2, 13.0)]);
}

#[test]
fn colored_row_scaling_uses_only_selected_rows_with_nonidentity_layout() {
    let model = ColoredRows::new();
    assert_eq!(model.structure.coloring().groups().len(), 2);
    let scales = algebraic_plan_row_scales(&model, &[0.0; 5], &[11.0], 0.0, &model.plan).unwrap();
    assert_eq!(scales, vec![3.0, 5.0, 7.0]);
    assert_eq!(
        model.full_calls.get(),
        0,
        "available row projections must be used"
    );
    let mut calls = model.selected_calls.borrow().clone();
    calls.sort_unstable();
    assert_eq!(calls, vec![1, 3, 4, 4]);
}

#[test]
fn colored_rows_preserve_local_matrix_placement_and_reverse_rows() {
    let mut model = ColoredRows::new();
    model.reverse_row = Some(3);
    assert_eq!(model.jacobian().unwrap(), expected_jacobian());
    assert_eq!(model.full_calls.get(), 0);
    let mut calls = model.selected_calls.borrow().clone();
    calls.sort_unstable();
    assert_eq!(calls, vec![1, 4, 4]);
}

#[test]
fn unavailable_colored_row_uses_one_full_evaluation_for_its_color() {
    let mut model = ColoredRows::new();
    model.missing_row = Some(1);
    assert_eq!(model.jacobian().unwrap(), expected_jacobian());
    assert_eq!(model.full_calls.get(), 1);
}

#[test]
fn colored_row_error_propagates_without_full_evaluation() {
    let mut model = ColoredRows::new();
    model.failing_row = Some(1);
    let error = model
        .jacobian()
        .expect_err("a failing selected row is not unavailable");
    assert!(error.to_string().contains("selected row failed"));
    assert_eq!(model.full_calls.get(), 0);
}

#[test]
fn seed_projection_rejects_mismatched_structure_and_restores_seed() {
    let mut model = ColoredRows::new();
    let mut blocks = model.plan.blocks.scalar_blocks().to_vec();
    blocks[0].rows = vec![4, 1];
    blocks[0].y_indices = vec![2, 1];
    model.plan.blocks = blocks.into();
    let mut seed = [0.0, 8.0, 9.0, 0.0, 0.0, 0.0];
    let original = seed;
    let error = project_algebraic_seed_with_plan(
        &model,
        &model.plan,
        &[0.0; 5],
        (
            AlgebraicProjectionArgs {
                parameters: &[11.0],
                time: 0.0,
                state_count: 0,
                tolerance: 1.0e-12,
            },
            &unnamed_singular_mode,
        ),
        &mut seed,
    )
    .expect_err("a checked structure from another block must be rejected");
    assert!(
        error.to_string().contains("structure is 3x3, expected 2x2"),
        "{error}"
    );
    assert_eq!(seed, original, "failed projection restores unknown seeds");
}

#[test]
fn singular_seed_projection_without_a_named_mode_reports_the_singular_matrix() {
    let mut model = ColoredRows::new();
    model.vanishing_row = Some(3);
    let mut seed = [0.0, 8.0, 9.0, 0.0, 0.0, 0.0];
    let original = seed;
    let error = project_algebraic_seed_with_plan(
        &model,
        &model.plan,
        &[0.0; 5],
        (
            AlgebraicProjectionArgs {
                parameters: &[11.0],
                time: 0.0,
                state_count: 0,
                tolerance: 1.0e-12,
            },
            &unnamed_singular_mode,
        ),
        &mut seed,
    )
    .expect_err("a vanishing row leaves the block singular");
    assert_eq!(seed, original, "failed projection restores unknown seeds");
    assert!(
        matches!(
            error,
            RuntimeSolveError::SingularProjectionSensitivity { ref reason }
                if reason.contains("singular")
        ),
        "{error}"
    );
}

#[test]
fn seed_projection_uses_coloring_and_preserves_known_directions() {
    let model = ColoredRows::new();
    let mut seed = [9.0, 8.0, 7.0, 2.0, 3.0, 0.0];
    project_algebraic_seed_with_plan(
        &model,
        &model.plan,
        &[0.0; 5],
        (
            AlgebraicProjectionArgs {
                parameters: &[11.0],
                time: 0.0,
                state_count: 0,
                tolerance: 1.0e-12,
            },
            &unnamed_singular_mode,
        ),
        &mut seed,
    )
    .unwrap();
    assert_eq!(seed, [0.0, -7.8, -11.0, 2.0, 3.0, 0.0]);
    assert_eq!(model.full_calls.get(), 0);
    assert_eq!(
        model.selected_calls.borrow().len(),
        10,
        "three RHS rows, four colored entries, and three certification rows"
    );
}

#[test]
fn refilling_a_jacobian_clears_old_entries_and_rechecks_the_layout() {
    let model = ColoredRows::new();
    let block = &model.plan.blocks.scalar_blocks()[0];
    let mut storage = BlockJacobian::zeros(1, 1);
    let compact = Some(&model.structure);
    for structure in [None, None, compact, compact, None] {
        storage.storage_mut().fill(f64::NAN);
        (storage, _) = initial::algebraic_block_jacobian(
            &model,
            (&[0.0; 5], &[11.0], 0.0),
            block,
            structure,
            Some(storage),
        )
        .unwrap();
        assert_eq!(storage.compact_storage().is_some(), structure.is_some());
        assert_eq!(storage.as_dense().as_ref(), &expected_jacobian());
    }
}

#[test]
fn a_structured_block_jacobian_stores_only_its_pattern_entries() {
    let model = ColoredRows::new();
    let block = &model.plan.blocks.scalar_blocks()[0];
    let (mut jacobian, _) = initial::algebraic_block_jacobian(
        &model,
        (&[0.0; 5], &[11.0], 0.0),
        block,
        Some(&model.structure),
        None,
    )
    .unwrap();
    assert!(jacobian.is_stored_in(model.structure.compact_layout()));
    assert_eq!(
        jacobian.storage_mut().len(),
        model.structure.compact_layout().len(),
        "one stored value per pattern entry, none for the rest of the block"
    );
    assert_eq!(jacobian.as_dense().into_owned(), expected_jacobian());
}

#[test]
fn refreshed_rows_compare_only_the_projected_coefficient_bits() {
    let model = ColoredRows::new();
    let block = &model.plan.blocks.scalar_blocks()[0];
    let pattern = model.structure.pattern();
    for mut matrix in [
        BlockJacobian::compact(model.structure.compact_layout()),
        BlockJacobian::zeros(3, 3),
    ] {
        // Row 0 reads solver slots 2 and 0 in that order. Slot 1 is outside
        // the row even though it belongs to the block.
        let mut gradient = [3.0, 0.0, 2.0];
        assert!(matrix.set_gradient_row(0, pattern, &block.y_indices, &gradient));
        assert_eq!(matrix[(0, 0)], 2.0);
        assert_eq!(matrix[(0, 1)], 3.0);
        gradient[1] = f64::NAN;
        assert!(!matrix.set_gradient_row(0, pattern, &block.y_indices, &gradient));
        for bits in [
            0,
            (-0.0_f64).to_bits(),
            f64::NAN.to_bits(),
            f64::NAN.to_bits() + 1,
        ] {
            gradient[0] = f64::from_bits(bits);
            assert!(matrix.set_gradient_row(0, pattern, &block.y_indices, &gradient));
            assert_eq!(matrix[(0, 1)].to_bits(), bits);
            assert!(!matrix.set_gradient_row(0, pattern, &block.y_indices, &gradient));
        }
    }
}

#[test]
fn column_support_uses_current_values_in_the_issued_placement() {
    let structure = ColoredRows::new().structure;
    for mut matrix in [
        BlockJacobian::compact(structure.compact_layout()),
        BlockJacobian::zeros(3, 3),
    ] {
        matrix[(0, 0)] = 1.0;
        matrix[(0, 1)] = -0.0;
        for value in [0.0, f64::from_bits(1), -0.0, f64::NAN, f64::INFINITY, 0.0] {
            matrix[(2, 1)] = value;
            for view in [Some(&structure), None] {
                assert!(!matrix.column_is_zero(0, view));
                assert_eq!(matrix.column_is_zero(1, view), value == 0.0);
                assert!(matrix.column_is_zero(2, view));
            }
        }
    }
}

#[test]
fn equal_coefficient_counts_do_not_authorize_foreign_column_slots() {
    let structure = ColoredRows::new().structure;
    // The last slot belongs to column 2 here and column 1 in the other layout.
    let layout =
        solve::CompactPatternLayout::packed_square(Box::new([0, 2, 3, 4]), Box::new([0, 1, 2, 2]))
            .unwrap();
    let mut matrix = BlockJacobian::compact(&std::sync::Arc::new(layout));
    matrix[(2, 2)] = 1.0;
    assert!(matrix.column_is_zero(1, Some(&structure)));
    assert!(!matrix.column_is_zero(2, Some(&structure)));
}

#[test]
fn compact_and_dense_storage_receive_the_same_colored_entries() {
    let model = ColoredRows::new();
    let block = &model.plan.blocks.scalar_blocks()[0];
    let compact = solve::ColoredJacobianStructure::derived(model.structure.pattern().clone());
    let fill = |storage| {
        initial::algebraic_block_jacobian_by_rows_in(
            &model,
            (&[0.0; 5], &[11.0], 0.0),
            (&block.rows, &block.y_indices),
            Some(&compact),
            storage,
        )
        .unwrap()
        .0
    };
    let through_slots = fill(BlockJacobian::compact(compact.compact_layout()));
    let by_coordinate = fill(BlockJacobian::zeros(3, 3));
    assert!(through_slots.is_stored_in(compact.compact_layout()));
    assert!(!by_coordinate.is_stored_in(compact.compact_layout()));
    assert_eq!(through_slots.as_dense().into_owned(), expected_jacobian());
    assert_eq!(by_coordinate.as_dense().into_owned(), expected_jacobian());
}
