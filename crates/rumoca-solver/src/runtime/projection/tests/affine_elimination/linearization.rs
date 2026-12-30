//! Reuse of an affine block's origin linearization under its certified
//! parameter snapshot.

use super::*;
use crate::runtime::projection::affine::Revision;
use std::cell::RefCell;

/// The cycle scaled by parameter `p[0]`: every row's gradient is `p[0]` times
/// the cycle's row. Every row but the first carries the parameter-static
/// gradient certificate on slot 0; the first has none.
struct ParameterScaledCycle {
    cycle: CyclicAffine,
    retains: bool,
    gradient_rows: RefCell<Vec<usize>>,
    revisions: RefCell<Vec<Revision>>,
}

const CERTIFIED_SLOTS: &[usize] = &[0];

impl ParameterScaledCycle {
    fn new(retains: bool) -> Self {
        let expected = (0..DIMENSION)
            .map(|row| 1.0 + row as f64 / 8.0)
            .collect::<Vec<_>>();
        Self {
            cycle: CyclicAffine::new(&[], &expected),
            retains,
            gradient_rows: RefCell::new(Vec::new()),
            revisions: RefCell::default(),
        }
    }

    fn project(&self, scale: f64) -> Vec<f64> {
        let mut y = vec![-10.0; DIMENSION];
        project_algebraics_with_plan_certified(
            self,
            &self.cycle.plan,
            &mut y,
            AlgebraicProjectionArgs {
                parameters: &[scale],
                time: 0.0,
                state_count: 0,
                tolerance: 1e-10,
            },
            ALGEBRAIC_PROJECTION_MAX_ITERS,
        )
        .unwrap();
        y
    }
}

impl ImplicitProjectionModel for ParameterScaledCycle {
    fn eval_residual(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.cycle.eval_residual(y, p, t, out)?;
        out.iter_mut().for_each(|value| *value *= p[0]);
        Ok(())
    }
    fn eval_jacobian_v(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.cycle.eval_jacobian_v(y, p, t, v, out)?;
        out.iter_mut().for_each(|value| *value *= p[0]);
        Ok(())
    }
    fn eval_implicit_jacobian_row(
        &self,
        row: usize,
        _: &[f64],
        p: &[f64],
        _: f64,
        gradient: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        self.gradient_rows.borrow_mut().push(row);
        for (column, entry) in gradient.iter_mut().enumerate() {
            *entry = p[0] * self.cycle.matrix[(row, column)];
        }
        Ok(true)
    }
    fn implicit_row_static_gradient_parameters(&self, row: usize) -> Option<&[usize]> {
        (row > 0).then_some(CERTIFIED_SLOTS)
    }
    fn algebraic_newton_cache(&self, _: usize) -> Option<&RefCell<SparseNewtonCache>> {
        self.retains.then_some(&self.cycle.cache)
    }
    fn solve_affine_torn_delta(
        &self,
        block: usize,
        system: ScaledNewtonSystem<'_>,
        out: &mut Vec<f64>,
    ) -> Option<()> {
        if let Some(revision) = system.revision {
            let mut seen = self.revisions.borrow_mut();
            if seen
                .last()
                .is_none_or(|v| v.current() != revision.current())
            {
                seen.push(revision.clone());
            }
        }
        self.cycle.solve_affine_torn_delta(block, system, out)
    }
    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        self.cycle.implicit_target(row)
    }
    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.cycle.plan
    }
    fn target_name_for_row(&self, _: usize) -> Option<String> {
        None
    }
    fn algebraic_projection_block_is_affine(&self, _: usize) -> bool {
        true
    }
    fn algebraic_projection_block_structure(
        &self,
        _: usize,
    ) -> Option<&solve::ColoredJacobianStructure> {
        self.cycle.algebraic_projection_block_structure(0)
    }
}

#[test]
fn partial_reconditioning_tracks_its_exact_predecessor_across_promotion() {
    let mut held = ParameterScaledCycle::new(true);
    let bits = |x: Vec<f64>| x.into_iter().map(f64::to_bits).collect::<Vec<_>>();
    // A fresh gradient with identical bits keeps its revision. The signed
    // zero change does issue one, even though the same pivot stays promoted.
    for pivot in [1.0, 1.0, 3.5, 0.0, 0.0, -0.0, -0.0, 0.75, -0.5] {
        let mut fresh = ParameterScaledCycle::new(false);
        fresh.cycle.matrix[(0, 0)] = pivot;
        held.cycle.matrix[(0, 0)] = pivot;
        assert_eq!(bits(held.project(2.0)), bits(fresh.project(2.0)));
        let size = if pivot == 0.0 { 2 } else { 1 };
        assert_eq!(held.cycle.cache.borrow().torn_reduced_size(), Some(size));
    }
    let seen = held.revisions.borrow();
    assert_eq!(seen.len(), 6);
    for pair in seen.windows(2) {
        let changes = pair[1].changes_since(Some(pair[0].current()));
        assert_eq!(changes, Some([0].as_slice()));
        assert_eq!(pair[1].changes_since(None), None);
    }
    assert_eq!(seen[2].changes_since(Some(seen[0].current())), None);
}

#[test]
fn a_certified_affine_linearization_is_reused_under_its_parameter_snapshot() {
    let retaining = ParameterScaledCycle::new(true);
    let forming = ParameterScaledCycle::new(false);
    let bits = |values: Vec<f64>| values.into_iter().map(f64::to_bits).collect::<Vec<_>>();
    let mut refilled = Vec::new();
    for scale in [2.0, 2.0, 2.0, 3.0, 3.0] {
        retaining.gradient_rows.borrow_mut().clear();
        assert_eq!(
            bits(retaining.project(scale)),
            bits(forming.project(scale)),
            "a reused linearization projects exactly as a formed one"
        );
        refilled.push(retaining.gradient_rows.borrow().clone());
    }
    let all = (0..DIMENSION).collect::<Vec<_>>();
    // Debug builds also form every reused linearization afresh to check it.
    let reused = std::iter::once(0)
        .chain(all.iter().copied().filter(|_| cfg!(debug_assertions)))
        .collect::<Vec<_>>();
    assert_eq!(refilled[0], all, "the first projection forms every row");
    assert_eq!(refilled[1], reused, "only the uncertified row is refilled");
    assert_eq!(refilled[2], reused);
    assert_eq!(refilled[3], all, "a changed snapshot forms every row again");
    assert_eq!(refilled[4], reused);
    assert_eq!(
        retaining.revisions.borrow().len(),
        2,
        "only a different scaled matrix needs a new revision"
    );
    // The fixture answers the rest of the projection model contract from its
    // cycle, scaled by the parameter where the residual is.
    assert_eq!(retaining.algebraic_projection_plan().blocks.len(), 1);
    assert_eq!(retaining.target_name_for_row(0), None);
    let (y, p, v) = (vec![0.0; DIMENSION], [2.0], vec![1.0; DIMENSION]);
    let (mut scaled, mut plain) = (vec![0.0; DIMENSION], vec![0.0; DIMENSION]);
    retaining
        .eval_jacobian_v(&y, &p, 0.0, &v, &mut scaled)
        .unwrap();
    retaining
        .cycle
        .eval_jacobian_v(&y, &p, 0.0, &v, &mut plain)
        .unwrap();
    assert_eq!(
        scaled,
        plain.iter().map(|value| 2.0 * value).collect::<Vec<_>>()
    );
    // A model without the certificate names no parameter snapshot.
    assert_eq!(
        retaining.cycle.implicit_row_static_gradient_parameters(1),
        None
    );
}
