//! The origin-bounded residual certificate decides exactly as the full row
//! scales at the candidate do.

use nalgebra::DMatrix;
use rumoca_ir_solve as solve;

use super::super::{BlockJacobian, ImplicitProjectionModel, RuntimeSolveError};
use super::{
    BlockMeasures, CertificateScales, OriginRowScales, algebraic_block_measures,
    algebraic_block_scales, fallback_targets, model_variable_scale,
    origin_bounded_residual_converged, scaled_residual_converged,
};

/// A block over `y[0..n]` whose rows target the unknowns, a coordinate
/// outside the block, or nothing, with per-coordinate nominal scales.
struct ScaledBlock {
    plan: solve::AlgebraicProjectionPlan,
    targets: Vec<Option<usize>>,
    nominals: Vec<f64>,
}

impl ImplicitProjectionModel for ScaledBlock {
    fn eval_residual(
        &self,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        _out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        Ok(())
    }

    fn eval_jacobian_v(
        &self,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        _v: &[f64],
        _out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        Ok(())
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        self.targets
            .get(row)
            .copied()
            .flatten()
            .map(solve::scalar_slot_y)
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }

    fn variable_scale_for_y_index(&self, index: usize) -> f64 {
        self.nominals[index]
    }
}

struct Random(u64);

impl Random {
    fn unit(&mut self) -> f64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 % 1_000_000) as f64 / 1_000_000.0
    }

    fn choose(&mut self, count: usize) -> usize {
        (self.unit() * count as f64) as usize % count
    }
}

fn magnitude(random: &mut Random) -> f64 {
    [
        0.0,
        5e-324,
        1e-310,
        1e-8,
        0.3,
        2.0,
        1e6,
        1e300,
        f64::INFINITY,
    ][random.choose(9)]
}

#[test]
fn origin_bounded_certificate_decides_as_the_full_row_scales() {
    let mut random = Random(0x2545_f491_4f6c_dd1d);
    let mut disagreements = 0;
    let (mut accepted, mut rejected) = (0, 0);
    for _ in 0..4000 {
        let n = 1 + random.choose(5);
        let block = solve::AlgebraicProjectionBlock {
            rows: (0..n).collect(),
            y_indices: (0..n).collect(),
            tearing: None,
            alternate_charts: Vec::new(),
        };
        let model = ScaledBlock {
            plan: solve::AlgebraicProjectionPlan {
                blocks: (vec![block.clone()]).into(),
            },
            targets: (0..n)
                .map(|row| [Some(row), Some(n), None][random.choose(3)])
                .collect(),
            nominals: (0..=n).map(|_| [1.0, 0.5, 1e3][random.choose(3)]).collect(),
        };
        let jacobian = DMatrix::from_fn(n, n, |_, _| {
            let sign = if random.unit() < 0.5 { -1.0 } else { 1.0 };
            sign * magnitude(&mut random) * random.unit()
        });
        let jacobian = BlockJacobian::dense(jacobian);
        let mut origin_y = (0..=n)
            .map(|_| (random.unit() - 0.5) * magnitude(&mut random).min(1e12))
            .collect::<Vec<_>>();
        let mut y = origin_y.clone();
        for index in 0..n {
            origin_y[index] = 0.0;
            y[index] = (random.unit() - 0.5) * [1.0, 1e3, 1e10][random.choose(3)];
        }
        let BlockMeasures {
            row_scales: origin_scales,
            variable_scales: origin_variable_scales,
            row_magnitudes: magnitudes,
            row_derived: derived,
        } = origin_measures(&model, &origin_y, &block, &jacobian);
        let (scales, _) = algebraic_block_scales(&model, &y, (&block, None), &jacobian, None);
        let tol = 1e-8;
        let residual = scales
            .iter()
            .map(|scale| tol * scale * [0.2, 0.9, 1.0, 1.1, 5.0][random.choose(5)])
            .collect::<Vec<_>>();
        let origin = OriginRowScales {
            jacobian: &jacobian,
            structure: None,
            scales: &origin_scales,
            magnitudes: &magnitudes,
            derived: &derived,
        };
        let bounded = origin_bounded_residual_converged(
            &y,
            &certificate_scales(&model, &block, &origin_y, &origin_variable_scales),
            &origin,
            &residual,
            tol,
        );
        let full = scaled_residual_converged(&residual, &scales, tol);
        disagreements += usize::from(bounded != full);
        if full {
            accepted += 1;
        } else {
            rejected += 1;
        }
    }
    assert_eq!(disagreements, 0);
    assert!(
        accepted > 100 && rejected > 100,
        "{accepted} accepted, {rejected} rejected"
    );
}

/// A contribution underflowing to zero at the origin puts the row on its
/// fallback scale there, while the refined coordinate forms a smaller scale
/// from the same entry: the origin shortcut must not accept that row.
#[test]
fn an_underflowed_origin_contribution_does_not_bound_the_row_scale() {
    let block = solve::AlgebraicProjectionBlock {
        rows: vec![0],
        y_indices: vec![0],
        tearing: None,
        alternate_charts: Vec::new(),
    };
    let model = ScaledBlock {
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![block.clone()]).into(),
        },
        targets: vec![Some(0)],
        nominals: vec![0.5, 1.0],
    };
    let jacobian = DMatrix::from_element(1, 1, 5e-324);
    let jacobian = BlockJacobian::dense(jacobian);
    let (origin_y, y) = (vec![0.0, 0.0], vec![100.0, 0.0]);
    let BlockMeasures {
        row_scales: origin_scales,
        variable_scales: origin_variable_scales,
        row_magnitudes: magnitudes,
        row_derived: derived,
    } = origin_measures(&model, &origin_y, &block, &jacobian);
    assert_eq!(
        5e-324 * 0.5,
        0.0,
        "the origin contribution underflows to zero"
    );
    assert_eq!(derived, [false]);
    let (scales, _) = algebraic_block_scales(&model, &y, (&block, None), &jacobian, None);
    let (residual, tol) = ([1e-12], 1e-8);
    let origin = OriginRowScales {
        jacobian: &jacobian,
        structure: None,
        scales: &origin_scales,
        magnitudes: &magnitudes,
        derived: &derived,
    };
    let full = scaled_residual_converged(&residual, &scales, tol);
    assert!(!full, "the full row scale at y rejects the residual");
    assert_eq!(
        origin_bounded_residual_converged(
            &y,
            &certificate_scales(&model, &block, &origin_y, &origin_variable_scales),
            &origin,
            &residual,
            tol
        ),
        full
    );
}

/// The certificate scales the affine projection resolves for `block` at the
/// origin `origin_y`, whose unknown scales are `origin_variable_scales`.
fn certificate_scales(
    model: &ScaledBlock,
    block: &solve::AlgebraicProjectionBlock,
    origin_y: &[f64],
    origin_variable_scales: &[f64],
) -> CertificateScales {
    CertificateScales {
        unknowns: block
            .y_indices
            .iter()
            .copied()
            .zip(origin_variable_scales.iter().copied())
            .collect(),
        fallbacks: fallback_targets(model, None, block)
            .into_iter()
            .map(|target| {
                target.map(|index| (index, model_variable_scale(model, index, origin_y[index])))
            })
            .collect(),
    }
}

/// The fixture is a projection model whose residual and directional
/// derivative the certificate never evaluates: both leave their outputs
/// untouched, and its plan is the one it was given.
/// One pass over each row gives its scale, its magnitude and whether the
/// scale is derived: a non-finite entry counts toward neither maximum, and a
/// row without a positive contribution takes its target's scale, or the scale
/// of the unknown at its own offset.
#[test]
fn block_measures_give_each_row_its_scale_magnitude_and_derived_flag() {
    let block = solve::AlgebraicProjectionBlock {
        rows: (0..4).collect(),
        y_indices: (0..4).collect(),
        tearing: None,
        alternate_charts: Vec::new(),
    };
    let model = ScaledBlock {
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![block.clone()]).into(),
        },
        targets: vec![Some(0), None, Some(2), Some(4)],
        nominals: vec![1.0, 0.5, 1e3, 2.0, 7.0],
    };
    #[rustfmt::skip]
    let jacobian = BlockJacobian::dense(DMatrix::from_row_slice(4, 4, &[
        2.0, -3.0, 0.0, 0.0,
        0.0, 0.0, 0.0, 0.0,
        f64::INFINITY, 1e-3, 0.0, 0.0,
        0.0, 0.0, 0.0, 0.0,
    ]));
    let y = [0.0; 5];
    let measures = origin_measures(&model, &y, &block, &jacobian);
    assert_eq!(measures.variable_scales, [1.0, 0.5, 1e3, 2.0]);
    assert_eq!(measures.row_scales, [2.0, 0.5, 5e-4, 7.0]);
    assert_eq!(measures.row_magnitudes, [3.0, 0.0, 1e-3, 0.0]);
    assert_eq!(measures.row_derived, [true, false, true, false]);
    let (row_scales, variable_scales) =
        algebraic_block_scales(&model, &y, (&block, None), &jacobian, None);
    assert_eq!(row_scales, measures.row_scales);
    assert_eq!(variable_scales, measures.variable_scales);
}

#[test]
fn compact_rows_track_signed_zero_and_outside_fallbacks() {
    let block = solve::AlgebraicProjectionBlock {
        rows: vec![0, 1],
        y_indices: vec![0, 1],
        tearing: None,
        alternate_charts: Vec::new(),
    };
    let model = ScaledBlock {
        plan: solve::AlgebraicProjectionPlan {
            blocks: vec![block.clone()].into(),
        },
        targets: vec![Some(2), None],
        nominals: vec![0.5, 2.0, 1.0],
    };
    let layout = std::sync::Arc::new(
        solve::CompactPatternLayout::packed_square(Box::new([0, 1, 2]), Box::new([0, 1])).unwrap(),
    );
    let targets = fallback_targets(&model, None, &block);
    let mut held = BlockJacobian::compact(&layout);
    let mut measures = origin_measures(&model, &[0.0; 3], &block, &held);
    for (values, outside, changed) in [
        ([0.0, 0.0], 1.0, false),
        ([0.0, 0.0], -5.0, true),
        ([-0.0, 0.0], 5.0, true),
        ([-0.0, 3.0], 5.0, true),
        ([2.0, 3.0], 5.0, true),
        ([2.0, 3.0], 9.0, false),
        ([0.0, 3.0], 9.0, true),
    ] {
        let y = [0.0, 0.0, outside];
        let mut next = BlockJacobian::compact(&layout);
        next.storage_mut().copy_from_slice(&values);
        let rows = next.changed_rows(&held).unwrap();
        assert_eq!(
            measures.remeasure(&model, &y, &targets, &next, None, rows),
            changed
        );
        let fresh = origin_measures(&model, &y, &block, &next);
        assert_eq!(measures.row_scales, fresh.row_scales);
        assert_eq!(measures.row_magnitudes, fresh.row_magnitudes);
        assert_eq!(measures.row_derived, fresh.row_derived);
        held = next;
    }
}

/// The measures of `block` at its origin `origin_y`, with the fallback
/// targets the model names for it alone.
fn origin_measures(
    model: &ScaledBlock,
    origin_y: &[f64],
    block: &solve::AlgebraicProjectionBlock,
    jacobian: &BlockJacobian,
) -> BlockMeasures {
    let targets = fallback_targets(model, None, block);
    algebraic_block_measures(model, origin_y, (block, &targets), jacobian, None)
}

#[test]
fn the_scaled_block_fixture_is_an_inert_projection_model() {
    let block = solve::AlgebraicProjectionBlock {
        rows: vec![0],
        y_indices: vec![0],
        tearing: None,
        alternate_charts: Vec::new(),
    };
    let model = ScaledBlock {
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![block.clone()]).into(),
        },
        targets: vec![None],
        nominals: vec![1.0],
    };
    let mut out = [7.0];
    model
        .eval_residual(&[1.0], &[], 0.0, &mut out)
        .expect("the residual is inert");
    model
        .eval_jacobian_v(&[1.0], &[], 0.0, &[1.0], &mut out)
        .expect("the directional derivative is inert");
    assert_eq!(out, [7.0]);
    assert_eq!(
        model.algebraic_projection_plan().blocks.scalar_blocks(),
        &[block]
    );
}
