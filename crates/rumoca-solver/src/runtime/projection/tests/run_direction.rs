//! A direction that takes the rows of an issued group of a run from one
//! execution of the group's program gives the bits, or the error, it gives
//! when every block evaluates its own row.

use super::*;

/// Elements of the run `z`.
const ELEMENTS: usize = 5;
/// Solver coordinates: two states, then `a`, `z`, `b` and `w`.
const A: usize = 2;
const Z: usize = 3;
const B: usize = Z + ELEMENTS;
const W: usize = B + 1;
const LEN: usize = W + 1;
/// Rows: `a`, the run, `b` and `w`.
const B_ROW: usize = 1 + ELEMENTS;
const W_ROW: usize = B_ROW + 1;

/// A linear system of singleton blocks: `3 a = x0 + feedback w`, the run
/// `z[i] = (1.5 + i) x[i % 2]`, `2 b = x1` and `7 w = z[0] + z[last] + b`.
/// With `split`, `b` also reads `z[1]`, every later element reads `b`, and
/// the plan solves `b` between them.
struct RunBlocks {
    plan: solve::AlgebraicProjectionPlan,
    inputs: Vec<Vec<usize>>,
    split: bool,
    feedback: f64,
    /// Whether the model names the run and answers it from one execution.
    issued: bool,
    fails: bool,
    /// Executions of the run's program for a direction, by either entry.
    executions: Cell<usize>,
    /// How often the kernel asked for the run from one execution.
    requests: Cell<usize>,
}

fn target(row: usize) -> usize {
    match row {
        0 => A,
        B_ROW => B,
        W_ROW => W,
        element => Z + element - 1,
    }
}

impl RunBlocks {
    fn new(split: bool) -> Self {
        let run = 1..=ELEMENTS;
        let rows: Vec<usize> = if split {
            [vec![0, 1, 2, B_ROW], (3..=ELEMENTS).collect(), vec![W_ROW]].concat()
        } else {
            [vec![0], run.collect(), vec![B_ROW, W_ROW]].concat()
        };
        let inputs = rows
            .iter()
            .map(|&row| {
                let mut reads = match row {
                    0 => vec![0, W],
                    B_ROW if split => vec![1, Z + 1],
                    B_ROW => vec![1],
                    W_ROW => vec![Z, Z + ELEMENTS - 1, B],
                    element if split && element > 2 => vec![(element - 1) % 2, B],
                    element => vec![(element - 1) % 2],
                };
                reads.push(target(row));
                reads.sort_unstable();
                reads
            })
            .collect();
        let block = |&row: &usize| solve::AlgebraicProjectionBlock {
            rows: vec![row],
            y_indices: vec![target(row)],
            tearing: None,
            alternate_charts: Vec::new(),
        };
        Self {
            plan: solve::AlgebraicProjectionPlan {
                blocks: rows.iter().map(block).collect::<Vec<_>>().into(),
            },
            inputs,
            split,
            feedback: 0.0,
            issued: true,
            fails: false,
            executions: Cell::new(0),
            requests: Cell::new(0),
        }
    }

    fn is_run_row(row: usize) -> bool {
        (1..=ELEMENTS).contains(&row)
    }

    /// One row of the system, which is linear: its residual at `v`, and its
    /// derivative in the direction `v`.
    fn row(&self, row: usize, v: &[f64]) -> f64 {
        match row {
            0 => 3.0 * v[A] - v[0] - self.feedback * v[W],
            B_ROW if self.split => 2.0 * v[B] - v[1] - v[Z + 1],
            B_ROW => 2.0 * v[B] - v[1],
            W_ROW => 7.0 * v[W] - v[Z] - v[Z + ELEMENTS - 1] - v[B],
            element => {
                let index = element - 1;
                let own = v[Z + index] - (1.5 + index as f64) * v[index % 2];
                if self.split && element > 2 {
                    own - 0.5 * v[B]
                } else {
                    own
                }
            }
        }
    }

    /// One execution of the run's program for a direction. The unit seed of a
    /// block's own unknown assembles its matrix and is no direction.
    fn execute(&self, v: &[f64]) -> Result<(), RuntimeSolveError> {
        let unit = v.iter().filter(|&&entry| entry != 0.0).count() == 1
            && v[Z..Z + ELEMENTS].contains(&1.0);
        if !unit {
            self.executions.set(self.executions.get() + 1);
        }
        if self.fails {
            return Err(RuntimeSolveError::solve_ir("the run's program fails"));
        }
        Ok(())
    }

    fn point(&self) -> DirectionPoint<'_, Self> {
        direction_point(self)
    }

    /// The seed and outcome of the state direction `v`, how often the run's
    /// program was executed for it and how often the run was requested.
    fn project(&self, v: [f64; 2], aid: DirectionAid<'_>) -> Projected {
        self.executions.set(0);
        self.requests.set(0);
        let mut seed = [4.0; LEN];
        seed[..2].copy_from_slice(&v);
        let outcome = self.point().project(&mut seed, aid);
        Projected {
            seed: seed.map(f64::to_bits),
            error: outcome.err().map(|error| error.to_string()),
            executions: self.executions.get(),
            requests: self.requests.get(),
        }
    }

    fn untouched(&self) -> UntouchedBlocks {
        UntouchedBlocks::record(&self.point(), vec![0.0; LEN]).unwrap()
    }

    /// The same system with every block evaluating its own row.
    fn by_rows(&self) -> Self {
        Self {
            issued: false,
            feedback: self.feedback,
            fails: self.fails,
            ..Self::new(self.split)
        }
    }

    /// The rows are linear, so a direction that solves them is a root.
    fn assert_solves(&self, projected: &Projected) {
        assert_eq!(projected.error, None);
        let seed = projected.seed.map(f64::from_bits);
        let scale = seed.iter().fold(1.0_f64, |scale, v| scale.max(v.abs()));
        let mut residual = [f64::NAN; W_ROW + 1];
        self.eval_residual(&seed, &[], 0.0, &mut residual).unwrap();
        assert!(
            residual.iter().all(|value| value.abs() <= 1e-12 * scale),
            "{residual:?}"
        );
    }
}

/// The point every direction of these systems is taken at.
fn direction_point<M: ImplicitProjectionModel>(model: &M) -> DirectionPoint<'_, M> {
    DirectionPoint {
        model,
        plan: model.algebraic_projection_plan(),
        y: &[1.0; LEN],
        args: AlgebraicProjectionArgs {
            parameters: &[],
            time: 0.0,
            state_count: 2,
            tolerance: 1e-10,
        },
        singular_mode: &unnamed_singular_mode,
    }
}

#[derive(Debug)]
struct Projected {
    seed: [u64; LEN],
    error: Option<String>,
    executions: usize,
    requests: usize,
}

impl ImplicitProjectionModel for RunBlocks {
    fn eval_residual(
        &self,
        y: &[f64],
        _: &[f64],
        _: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        for (row, out) in (0..=W_ROW).zip(out) {
            *out = self.row(row, y);
        }
        Ok(())
    }

    fn eval_jacobian_v(
        &self,
        _: &[f64],
        _: &[f64],
        _: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        for (row, out) in (0..=W_ROW).zip(out) {
            *out = self.row(row, v);
        }
        Ok(())
    }

    fn eval_implicit_jacobian_v_row(
        &self,
        row: usize,
        _: &[f64],
        _: &[f64],
        _: f64,
        v: &[f64],
    ) -> Result<Option<f64>, RuntimeSolveError> {
        if Self::is_run_row(row) {
            self.execute(v)?;
        }
        Ok(Some(self.row(row, v)))
    }

    fn projection_run(&self, block_index: usize) -> Option<usize> {
        let block = self.plan.blocks.scalar_blocks().get(block_index)?;
        (self.issued && Self::is_run_row(block.rows[0])).then_some(0)
    }

    fn eval_run_jacobian_v(
        &self,
        blocks: std::ops::Range<usize>,
        _: (&[f64], &[f64], f64),
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        assert!(
            self.issued,
            "only the model that names the run is asked for it"
        );
        let rows = self.plan.blocks.scalar_blocks()[blocks]
            .iter()
            .map(|block| block.rows[0])
            .collect::<Vec<_>>();
        assert!(rows.len() > 1 && rows.iter().all(|&row| Self::is_run_row(row)));
        assert_eq!(rows.len(), out.len(), "one value for each block");
        self.requests.set(self.requests.get() + 1);
        self.execute(seed)?;
        for (out, row) in out.iter_mut().zip(rows) {
            *out = self.row(row, seed);
        }
        Ok(())
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(target(row)))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }

    fn algebraic_seed_inputs(&self, block_index: usize) -> Option<&[usize]> {
        Some(&self.inputs[block_index])
    }
}

const DIRECTIONS: [[f64; 2]; 7] = [
    [1.0, 0.0],
    [0.0, 1.0],
    [0.3, -0.7],
    [0.0, 0.0],
    [1e-300, 0.0],
    [-0.0, 0.0],
    [-7.5e12, 0.1],
];

/// Each pass of a direction, the right-hand sides and the certificate,
/// executes the run's program once where its elements execute it once each.
#[test]
fn a_run_is_executed_once_in_each_pass_and_keeps_every_bit() {
    let model = RunBlocks::new(false);
    let by_rows = model.by_rows();
    for v in DIRECTIONS {
        let run = model.project(v, DirectionAid::Alone);
        let rows = by_rows.project(v, DirectionAid::Alone);
        model.assert_solves(&run);
        assert_eq!(run.seed, rows.seed, "direction {v:?}");
        assert_eq!((run.executions, run.requests), (2, 2), "direction {v:?}");
        assert_eq!(
            (rows.executions, rows.requests),
            (2 * ELEMENTS, 0),
            "direction {v:?}"
        );
    }
}

/// A block between two elements may write what the later one reads, so each
/// part of the run is executed where the pass reaches it.
#[test]
fn a_run_another_block_splits_is_executed_for_each_part() {
    let model = RunBlocks::new(true);
    let by_rows = model.by_rows();
    for v in DIRECTIONS {
        let run = model.project(v, DirectionAid::Alone);
        let rows = by_rows.project(v, DirectionAid::Alone);
        model.assert_solves(&run);
        assert_eq!(run.seed, rows.seed, "direction {v:?}");
        assert_eq!((run.executions, run.requests), (4, 4), "direction {v:?}");
    }
    let moved = model.project([0.0, 1.0], DirectionAid::Alone).seed;
    assert_ne!(
        f64::from_bits(moved[Z + 2]),
        0.0,
        "an element after `b` follows the state only `b` reads"
    );
}

#[test]
fn a_failing_run_reports_its_rows_error_and_restores_the_seed() {
    for split in [false, true] {
        let mut model = RunBlocks::new(split);
        model.fails = true;
        let by_rows = model.by_rows();
        for v in DIRECTIONS {
            let run = model.project(v, DirectionAid::Alone);
            let rows = by_rows.project(v, DirectionAid::Alone);
            let error = run.error.as_deref().expect("the run's program fails");
            assert!(error.contains("the run's program fails"), "{error}");
            assert_eq!(run.error, rows.error, "direction {v:?}");
            let mut restored = [4.0; LEN];
            restored[..2].copy_from_slice(&v);
            assert_eq!(run.seed, restored.map(f64::to_bits), "direction {v:?}");
            assert_eq!(run.seed, rows.seed, "direction {v:?}");
        }
    }
}

/// The system of [`RunBlocks`] by a model that names the run and has no
/// execution for it.
struct NamesRunOnly(RunBlocks);

impl ImplicitProjectionModel for NamesRunOnly {
    fn eval_residual(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.0.eval_residual(y, p, t, out)
    }

    fn eval_jacobian_v(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.0.eval_jacobian_v(y, p, t, v, out)
    }

    fn eval_implicit_jacobian_v_row(
        &self,
        row: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
    ) -> Result<Option<f64>, RuntimeSolveError> {
        self.0.eval_implicit_jacobian_v_row(row, y, p, t, v)
    }

    fn projection_run(&self, block_index: usize) -> Option<usize> {
        self.0.projection_run(block_index)
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        self.0.implicit_target(row)
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        self.0.algebraic_projection_plan()
    }
}

/// The model that names a run is the one that executes it. One that does not
/// is refused where a pass first asks for the run, and the seed is restored.
#[test]
fn a_model_that_names_a_run_and_has_no_execution_for_it_is_refused() {
    for split in [false, true] {
        let model = NamesRunOnly(RunBlocks::new(split));
        let mut seed = [4.0; LEN];
        seed[..2].copy_from_slice(&[0.3, -0.7]);
        let error = direction_point(&model)
            .project(&mut seed, DirectionAid::Alone)
            .expect_err("the run has no execution")
            .to_string();
        assert!(
            error.contains("a projection model that names a run executes it"),
            "{error}"
        );
        let mut restored = [4.0; LEN];
        restored[..2].copy_from_slice(&[0.3, -0.7]);
        assert_eq!(seed.map(f64::to_bits), restored.map(f64::to_bits));
        assert_eq!(model.0.executions.get(), 0, "no row was evaluated instead");
    }
}

/// One row of a group's execution is the whole direction of a block of one
/// row only. A model that names a group for a block of several rows is
/// refused where the pass reaches that block, whatever follows it, and the
/// seed is restored.
#[test]
fn a_group_named_for_a_block_of_several_rows_is_refused() {
    // The run's second and third elements as one block, then all of them.
    for (first, merged, requests) in [(2, 2, 1), (1, ELEMENTS, 0)] {
        let mut model = RunBlocks::new(false);
        let mut blocks = model.plan.blocks.scalar_blocks().to_vec();
        for _ in 1..merged {
            let next = blocks.remove(first + 1);
            blocks[first].rows.extend(next.rows);
            blocks[first].y_indices.extend(next.y_indices);
            let reads = model.inputs.remove(first + 1);
            model.inputs[first].extend(reads);
        }
        model.inputs[first].sort_unstable();
        model.inputs[first].dedup();
        model.plan = solve::AlgebraicProjectionPlan {
            blocks: blocks.into(),
        };
        let projected = model.project([0.3, -0.7], DirectionAid::Alone);
        let error = projected.error.as_deref().expect("its rows name the group");
        assert!(
            error.contains("a block that names a group has one row"),
            "{error}"
        );
        let mut restored = [4.0; LEN];
        restored[..2].copy_from_slice(&[0.3, -0.7]);
        assert_eq!(projected.seed, restored.map(f64::to_bits));
        assert_eq!(
            projected.requests, requests,
            "the group was executed for the blocks before block {first} only"
        );
    }
}

/// A direction reaches the elements that read what it changes and takes the
/// others from the zero direction, whichever way the run is evaluated.
#[test]
fn a_run_shares_the_zero_direction_as_its_elements_do() {
    for split in [false, true] {
        let model = RunBlocks::new(split);
        let by_rows = model.by_rows();
        let (untouched, untouched_by_rows) = (model.untouched(), by_rows.untouched());
        for v in DIRECTIONS {
            let alone = by_rows.project(v, DirectionAid::Alone);
            let rows = by_rows.project(v, DirectionAid::Untouched(&untouched_by_rows));
            let run = model.project(v, DirectionAid::Untouched(&untouched));
            model.assert_solves(&run);
            assert_eq!(run.seed, alone.seed, "direction {v:?}, split {split}");
            assert_eq!(rows.seed, alone.seed, "direction {v:?}, split {split}");
            assert_eq!(
                run.executions == 0,
                rows.executions == 0,
                "direction {v:?}, split {split}"
            );
            assert!(run.executions <= rows.executions.min(if split { 4 } else { 2 }));
        }
        // The second state reaches the odd elements only: the even ones come
        // from the zero direction between them.
        let odd = model.project([0.0, 1.0], DirectionAid::Untouched(&untouched));
        if !split {
            assert_eq!((odd.executions, odd.requests), (2, 2));
        }
        let zero = model.project([0.0, 0.0], DirectionAid::Untouched(&untouched));
        assert_eq!((zero.executions, zero.requests), (0, 0));
    }
}

/// The first block reads the last, so one pass leaves a residual and the
/// refinement moves every block again; the next certificate executes the run
/// once more, at the refined seed.
#[test]
fn a_refined_direction_keeps_every_bit() {
    for split in [false, true] {
        let mut model = RunBlocks::new(split);
        model.feedback = 1e-4;
        let by_rows = model.by_rows();
        let (untouched, untouched_by_rows) = (model.untouched(), by_rows.untouched());
        for v in DIRECTIONS {
            let run = model.project(v, DirectionAid::Alone);
            let rows = by_rows.project(v, DirectionAid::Alone);
            assert_eq!((&run.error, &rows.error), (&None, &None));
            assert_eq!(run.seed, rows.seed, "direction {v:?}, split {split}");
            let shared = model.project(v, DirectionAid::Untouched(&untouched));
            let shared_rows = by_rows.project(v, DirectionAid::Untouched(&untouched_by_rows));
            assert_eq!(shared.seed, rows.seed, "direction {v:?}, split {split}");
            assert_eq!(
                shared_rows.seed, rows.seed,
                "direction {v:?}, split {split}"
            );
        }
        let refined = model.project([1.0, 0.0], DirectionAid::Alone);
        assert!(
            refined.requests > if split { 4 } else { 2 },
            "the certificate after a refinement asks for the run again"
        );
    }
}
