//! Evaluation of checked multi-lane tangent programs.

mod schedule;
mod sweep;
#[cfg(test)]
mod tests;

use std::cell::RefCell;
use std::rc::Rc;
use std::sync::Arc;

use rumoca_ir_solve::{ColoredTangentPlan, TangentLaneProgram, TornTangentPlan};

pub use schedule::{TornTangentProgram, eval_torn_tangent_schedule};

use crate::linalg::residual_entry;
use crate::{
    EvalSolveError, OutputCursor, PreparedRowEval, RowEvalContext, RowEvalScratch,
    RowInputRequirements, SimulationRuntimeState, eval_row_prepared_maybe_fast,
    row_input_requirements, validate_input_requirements, validate_output_len,
};

/// A [`TangentLaneProgram`] prepared for repeated evaluation.
///
/// Seeds are element-major (`seed[i * lanes + l]` is lane `l` of seed index
/// `i`) and outputs lane-major (`out[l * m + o]` is lane `l` of output `o`).
pub struct PreparedTangentLaneProgram {
    program: TangentLaneProgram,
    /// The inputs the program reads, derived once; an error is reported at
    /// every evaluation.
    requirements: Result<RowInputRequirements, EvalSolveError>,
    scratch: RefCell<RowEvalScratch>,
}

impl PreparedTangentLaneProgram {
    #[must_use]
    pub fn new(program: TangentLaneProgram) -> Self {
        Self {
            requirements: row_input_requirements(program.ops()),
            program,
            scratch: RefCell::new(RowEvalScratch::default()),
        }
    }

    #[must_use]
    pub const fn program(&self) -> &TangentLaneProgram {
        &self.program
    }

    /// Evaluate every lane of every output into `out`.
    pub fn eval(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
        out: &mut [f64],
    ) -> Result<(), EvalSolveError> {
        let local_runtime_state;
        let context = match context.runtime_state {
            Some(_) => context,
            None => {
                local_runtime_state = SimulationRuntimeState::new();
                context.with_runtime_state(&local_runtime_state)
            }
        };
        let ops = self.program.ops();
        validate_output_len(out, self.program.lanes() * self.program.lane_outputs())?;
        validate_input_requirements(self.requirements.clone()?, y, p, context.seed)?;
        let mut scratch = self.scratch.borrow_mut();
        let mut sink = OutputCursor::new(out);
        eval_row_prepared_maybe_fast(
            PreparedRowEval::new(ops, self.program.register_count(), y, p, t, context),
            true,
            &mut scratch,
            &mut sink,
        )
    }
}

/// The point and context one tangent evaluation reads.
#[derive(Clone, Copy)]
pub struct TangentPoint<'a> {
    pub y: &'a [f64],
    pub p: &'a [f64],
    pub t: f64,
    pub context: RowEvalContext<'a>,
}

/// The reduced tear Jacobian and the recovered-coordinate sensitivities of
/// one torn block, both column-major with one column per tear, the order the
/// one-direction forms make them in.
#[derive(Clone, Debug, PartialEq)]
pub struct TornTangentJacobian {
    pub residual: Vec<f64>,
    pub recovered: Vec<f64>,
}

/// Column-major destinations for a reduced Jacobian. A projection that
/// needs only residuals can omit the copy of the recovered sensitivities.
/// All seed updates and coefficient checks still run. Only a successful
/// evaluation makes the contents usable.
pub struct TornTangentMut<'a> {
    pub residual: &'a mut [f64],
    pub recovered: Option<&'a mut [f64]>,
}

impl TornTangentMut<'_> {
    fn check_shape(&self, tears: usize, steps: usize) -> Result<(), EvalSolveError> {
        if tears.checked_mul(tears) != Some(self.residual.len())
            || self
                .recovered
                .as_ref()
                .is_some_and(|out| steps.checked_mul(tears) != Some(out.len()))
        {
            return Err(EvalSolveError::InvalidRow {
                message: "torn tangent output differs from the issued shape".into(),
                span: None,
            });
        }
        Ok(())
    }

    fn recover(&mut self, index: usize, value: f64) {
        if let Some(out) = &mut self.recovered {
            out[index] = value;
        }
    }
}

impl TornTangentJacobian {
    fn collect<E>(
        tears: usize,
        steps: usize,
        evaluate: impl FnOnce(TornTangentMut<'_>) -> Result<Option<()>, E>,
    ) -> Result<Option<Self>, E> {
        let mut residual = vec![0.0; tears * tears];
        let mut recovered = vec![0.0; steps * tears];
        let result = evaluate(TornTangentMut {
            residual: &mut residual,
            recovered: Some(&mut recovered),
        })?;
        Ok(result.map(|()| Self {
            residual,
            recovered,
        }))
    }
}

/// Answers one JVP program of a one-direction plan: `(program, seed, out)`,
/// `Ok(false)` to decline before execution; admitted errors are never declines.
pub type DirectionCall<'a, E = EvalSolveError> =
    dyn FnMut(usize, &[f64], &mut Vec<f64>) -> Result<bool, E> + 'a;

/// Receives one swept program's outputs and may write the seed the next
/// program reads: `(program, outputs, seed)`.
pub type DirectionCommit<'a, E = EvalSolveError> =
    dyn FnMut(usize, &[f64], &mut [f64]) -> Result<(), E> + 'a;

/// Runs an ordered list of one-direction JVP programs as one committing
/// sweep: `(programs, seed, commit)`, each program committing before the next
/// reads the seed. `Ok(false)` declines before any program executes; a
/// commit's error stops the sweep and is returned unchanged.
pub type DirectionSweep<'a, E = EvalSolveError> =
    dyn FnMut(&[usize], &mut [f64], &mut DirectionCommit<'_, E>) -> Result<bool, E> + 'a;

/// The sweep buffers of one [`TornTangentEvaluator`], kept between evaluations
/// so a sweep allocates and zeroes nothing proportional to the point. `seed`
/// is element-major, sized to the point times the lane count (one lane for a
/// one-direction plan),
/// and all zero between evaluations: a sweep writes only its tear and step
/// target entries and restores exactly those. `out` holds one program's
/// lane outputs, every entry of which the program writes.
#[derive(Default)]
struct LaneBuffers {
    seed: Vec<f64>,
    out: Vec<f64>,
    coefficients: Vec<f64>,
}

/// A [`TornTangentPlan`] prepared for repeated evaluation.
pub struct TornTangentEvaluator {
    plan: TornTangentPlan,
    programs: Vec<PreparedTangentLaneProgram>,
    /// The JVP rows a one-direction plan evaluates.
    directions: Option<std::rc::Rc<crate::PreparedScalarProgramBlock>>,
    /// The fresh program lists a one-direction plan sweeps, fixed with it.
    sweep_lists: sweep::SweepLists,
    /// The sweep buffers, kept between evaluations; see [`LaneBuffers`].
    buffers: RefCell<LaneBuffers>,
}

impl TornTangentEvaluator {
    /// Prepare `plan` over the JVP rows `jvp` it was derived from.
    pub fn new(
        plan: TornTangentPlan,
        jvp: &rumoca_ir_solve::ScalarProgramBlock,
    ) -> Result<Self, EvalSolveError> {
        Self::sharing_directions(plan, jvp, &mut None)
    }

    /// [`Self::new`] for one of several evaluators over the same JVP rows
    /// `jvp`: the first one-direction plan prepares them into `shared`, and
    /// every later one reads that same preparation.
    pub fn sharing_directions(
        plan: TornTangentPlan,
        jvp: &rumoca_ir_solve::ScalarProgramBlock,
        shared: &mut Option<std::rc::Rc<crate::PreparedScalarProgramBlock>>,
    ) -> Result<Self, EvalSolveError> {
        plan.square_dimension()
            .map_err(|error| EvalSolveError::InvalidRow {
                message: error.to_string(),
                span: None,
            })?;
        let directions = if plan.directional() {
            if shared.is_none() {
                *shared = Some(std::rc::Rc::new(crate::PreparedScalarProgramBlock::new(
                    jvp.clone(),
                )?));
            }
            shared.clone()
        } else {
            None
        };
        let programs = plan
            .programs()
            .iter()
            .cloned()
            .map(PreparedTangentLaneProgram::new)
            .collect();
        let sweep_lists = sweep::SweepLists::new(&plan);
        Ok(Self {
            plan,
            programs,
            directions,
            sweep_lists,
            buffers: RefCell::new(LaneBuffers::default()),
        })
    }

    #[must_use]
    pub const fn plan(&self) -> &TornTangentPlan {
        &self.plan
    }

    /// Evaluate the reduced tear Jacobian at `point`, whose causal
    /// coordinates hold the sweep of its tears. `None` when a causal
    /// coefficient is not finite ([`causal_coefficient_is_finite`]).
    pub fn eval(
        &self,
        point: TangentPoint<'_>,
    ) -> Result<Option<TornTangentJacobian>, EvalSolveError> {
        self.eval_through(point, &mut |_, _, _| Ok(false))
    }

    /// [`Self::eval`] with `call` answering a one-direction plan's JVP
    /// programs: `call(program, seed, out)` writes the program's outputs under
    /// `seed` and returns `Ok(true)`, or returns `Ok(false)` before execution
    /// to leave the program to the prepared reference evaluator. Admitted
    /// errors propagate unchanged. It must give the prepared evaluator's values.
    pub fn eval_through<E: From<EvalSolveError>>(
        &self,
        point: TangentPoint<'_>,
        call: &mut DirectionCall<'_, E>,
    ) -> Result<Option<TornTangentJacobian>, E> {
        self.eval_through_sweeps(point, call, &mut |_, _, _| Ok(false))
    }

    /// [`Self::eval_through`], first offering a one-direction plan's passes
    /// to `sweep`: one sweep for the step coefficients and one per tear column.
    /// An owner that declines the first sweep, before any program runs, is
    /// answered program by program through `call`; once a sweep has run, a
    /// later decline is an error, never a replay. Values equal `call`'s.
    pub fn eval_through_sweeps<E: From<EvalSolveError>>(
        &self,
        point: TangentPoint<'_>,
        call: &mut DirectionCall<'_, E>,
        sweep: &mut DirectionSweep<'_, E>,
    ) -> Result<Option<TornTangentJacobian>, E> {
        TornTangentJacobian::collect(
            self.plan.tear_targets().len(),
            self.plan.steps().len(),
            |output| self.eval_into(point, output, call, sweep),
        )
    }

    /// [`Self::eval_through_sweeps`] into the caller's projection workspace.
    /// Reject a shape mismatch before asking either execution owner to run.
    pub fn eval_into<E: From<EvalSolveError>>(
        &self,
        point: TangentPoint<'_>,
        mut output: TornTangentMut<'_>,
        call: &mut DirectionCall<'_, E>,
        sweep: &mut DirectionSweep<'_, E>,
    ) -> Result<Option<()>, E> {
        output.check_shape(self.plan.tear_targets().len(), self.plan.steps().len())?;
        let lanes = if self.directions.is_some() {
            1
        } else {
            self.plan.lanes()
        };
        let mut buffers = self.buffers.borrow_mut();
        let LaneBuffers {
            seed,
            out,
            coefficients,
        } = &mut *buffers;
        if seed.len() != point.y.len() * lanes {
            seed.clear();
            seed.resize(point.y.len() * lanes, 0.0);
        }
        let result = match &self.directions {
            Some(directions) => {
                match self.eval_direction_sweeps(sweep, seed, coefficients, &mut output) {
                    Ok(sweep::Swept::Complete) => Ok(Some(())),
                    Ok(sweep::Swept::NonFinite) => Ok(None),
                    Ok(sweep::Swept::Declined) => self.eval_directions(
                        directions,
                        point,
                        call,
                        (seed, out),
                        coefficients,
                        output,
                    ),
                    Err(error) => Err(error),
                }
            }
            None => self
                .eval_lanes_through(point, seed, out, output)
                .map_err(E::from),
        };
        for &target in self.plan.tear_targets() {
            seed[target * lanes..(target + 1) * lanes].fill(0.0);
        }
        for step in self.plan.steps() {
            seed[step.target * lanes..(step.target + 1) * lanes].fill(0.0);
        }
        result
    }

    /// The multi-lane sweep of [`Self::eval_through`] over `seed`, which is
    /// all zero on entry; it writes only tear and step target entries.
    fn eval_lanes_through(
        &self,
        point: TangentPoint<'_>,
        seed: &mut [f64],
        out: &mut Vec<f64>,
        mut output: TornTangentMut<'_>,
    ) -> Result<Option<()>, EvalSolveError> {
        let lanes = self.plan.lanes();
        let tears = lanes - 1;
        let steps = self.plan.steps();
        for (column, &target) in self.plan.tear_targets().iter().enumerate() {
            seed[target * lanes + column] = 1.0;
        }
        let mut outputs = 0;
        for (index, step) in steps.iter().enumerate() {
            if step.group > 0 {
                let group = &steps[index..index + step.group];
                seed_group(seed, group, (lanes, tears), 1.0);
                outputs = self.eval_lanes(point, seed, step.source.program, out)?;
                seed_group(seed, group, (lanes, tears), 0.0);
            }
            let tangent = |lane: usize| out[lane * outputs + step.source.output];
            let coefficient = tangent(tears);
            if !causal_coefficient_is_finite(coefficient) {
                return Ok(None);
            }
            for lane in 0..tears {
                let value = residual_entry(tangent(lane), coefficient);
                seed[step.target * lanes + lane] = value;
                output.recover(lane * steps.len() + index, value);
            }
        }
        for (row, entry) in self.plan.residuals().iter().enumerate() {
            if entry.group > 0 {
                outputs = self.eval_lanes(point, seed, entry.source.program, out)?;
            }
            for lane in 0..tears {
                output.residual[lane * tears + row] = out[lane * outputs + entry.source.output];
            }
        }
        Ok(Some(()))
    }

    /// The one-direction form: every step's coefficient with its target seeded
    /// alone, then each tear column's tangents through the steps in sweep
    /// order and the reduced rows. Each value equals its lane in the
    /// multi-lane form.
    fn eval_directions<E: From<EvalSolveError>>(
        &self,
        directions: &crate::PreparedScalarProgramBlock,
        point: TangentPoint<'_>,
        call: &mut DirectionCall<'_, E>,
        (seed, out): (&mut [f64], &mut Vec<f64>),
        coefficients: &mut Vec<f64>,
        mut output: TornTangentMut<'_>,
    ) -> Result<Option<()>, E> {
        let tears = self.plan.lanes() - 1;
        let steps = self.plan.steps();
        let mut direction = |seed: &[f64], program: usize, out: &mut Vec<f64>| {
            if call(program, seed, out)? {
                return Ok(());
            }
            directions
                .eval_row_outputs_unchecked_with_context(
                    program,
                    point.y,
                    point.p,
                    point.t,
                    RowEvalContext {
                        seed: Some(seed),
                        ..point.context
                    },
                    out,
                )
                .map_err(E::from)
        };
        coefficients.clear();
        for (index, step) in steps.iter().enumerate() {
            if step.group == 0 {
                continue;
            }
            let group = &steps[index..index + step.group];
            seed_group(seed, group, (1, 0), 1.0);
            direction(seed, step.source.program, out)?;
            seed_group(seed, group, (1, 0), 0.0);
            coefficients.extend(group.iter().map(|member| out[member.source.output]));
            if coefficients[index..]
                .iter()
                .any(|coefficient| !causal_coefficient_is_finite(*coefficient))
            {
                return Ok(None);
            }
        }
        for (column, &tear) in self.plan.tear_targets().iter().enumerate() {
            seed[tear] = 1.0;
            for (index, step) in steps.iter().enumerate() {
                let fresh = step.group > 0;
                fresh
                    .then(|| direction(seed, step.source.program, out))
                    .transpose()?;
                let value = residual_entry(out[step.source.output], coefficients[index]);
                seed[step.target] = value;
                output.recover(column * steps.len() + index, value);
            }
            for (row, entry) in self.plan.residuals().iter().enumerate() {
                let fresh = entry.group > 0;
                fresh
                    .then(|| direction(seed, entry.source.program, out))
                    .transpose()?;
                output.residual[column * tears + row] = out[entry.source.output];
            }
            seed[tear] = 0.0;
            for step in steps {
                seed[step.target] = 0.0;
            }
        }
        Ok(Some(()))
    }

    /// Evaluate lane program `program` under `seed` into `out`; the number of
    /// outputs per lane.
    fn eval_lanes(
        &self,
        point: TangentPoint<'_>,
        seed: &[f64],
        program: usize,
        out: &mut Vec<f64>,
    ) -> Result<usize, EvalSolveError> {
        let prepared = &self.programs[program];
        let outputs = prepared.program().lane_outputs();
        out.resize(self.plan.lanes() * outputs, 0.0);
        prepared.eval(
            point.y,
            point.p,
            point.t,
            RowEvalContext {
                seed: Some(seed),
                ..point.context
            },
            out,
        )?;
        Ok(outputs)
    }
}

/// Whether a causal step's evaluated coefficient admits the division that
/// recovers its target. Construction proves every retained step's coefficient
/// a nonzero constant (SPEC_0043 §4), and the forward tangent of a row
/// whose other terms do not read the target equals that constant, so a zero
/// here is a construction defect a debug build asserts against. Run-time
/// values can still make it non-finite (a zero tangent times an infinite
/// partial is NaN), which declines the torn solve.
#[must_use]
pub fn causal_coefficient_is_finite(coefficient: f64) -> bool {
    debug_assert_ne!(
        coefficient, 0.0,
        "a causal step's coefficient is proven nonzero at construction"
    );
    coefficient.is_finite()
}

/// Set lane `lane` of every member target of `group` in a seed with `stride`
/// lanes per coordinate to `value`.
fn seed_group(
    seed: &mut [f64],
    group: &[rumoca_ir_solve::TornTangentStep],
    (stride, lane): (usize, usize),
    value: f64,
) {
    for member in group {
        seed[member.target * stride + lane] = value;
    }
}

/// A [`ColoredTangentPlan`] prepared for repeated evaluation.
pub struct ColoredTangentEvaluator {
    plan: ColoredTangentPlan,
    programs: Vec<Rc<PreparedTangentLaneProgram>>,
}

/// The prepared lane programs that several colored evaluators share: each
/// widened program (by identity) is prepared once, with one scratch.
#[derive(Default)]
pub struct PreparedLaneCatalog {
    entries: Vec<(Arc<TangentLaneProgram>, Rc<PreparedTangentLaneProgram>)>,
}

impl PreparedLaneCatalog {
    fn prepare(&mut self, program: &Arc<TangentLaneProgram>) -> Rc<PreparedTangentLaneProgram> {
        if let Some((_, prepared)) = self
            .entries
            .iter()
            .find(|(widened, _)| Arc::ptr_eq(widened, program))
        {
            return Rc::clone(prepared);
        }
        let prepared = Rc::new(PreparedTangentLaneProgram::new(TangentLaneProgram::clone(
            program,
        )));
        self.entries
            .push((Arc::clone(program), Rc::clone(&prepared)));
        prepared
    }
}

impl ColoredTangentEvaluator {
    #[must_use]
    pub fn new(plan: ColoredTangentPlan) -> Self {
        Self::sharing(plan, &mut PreparedLaneCatalog::default())
    }

    /// [`Self::new`] for one of several evaluators whose plans share widened
    /// programs: each is prepared once into `catalog`.
    #[must_use]
    pub fn sharing(plan: ColoredTangentPlan, catalog: &mut PreparedLaneCatalog) -> Self {
        let programs = plan
            .programs()
            .iter()
            .map(|program| catalog.prepare(program))
            .collect();
        Self { plan, programs }
    }

    #[must_use]
    pub const fn plan(&self) -> &ColoredTangentPlan {
        &self.plan
    }

    /// Evaluate every placement into the column-major buffer `out` (length
    /// [`ColoredTangentPlan::output_len`]), leaving other entries untouched.
    /// `seed_len` is the length of one direction of the application's seed.
    pub fn eval(
        &self,
        (y, p, t): (&[f64], &[f64], f64),
        context: RowEvalContext<'_>,
        seed_len: usize,
        out: &mut [f64],
    ) -> Result<(), EvalSolveError> {
        validate_output_len(out, self.plan.output_len())?;
        let mut values = Vec::new();
        for call in self.plan.calls() {
            let prepared = &self.programs[call.program];
            let lanes = call.colors.len();
            let mut seed = vec![0.0; seed_len * lanes];
            let seeded = call.colors.iter().enumerate().flat_map(|(lane, &color)| {
                self.plan.color_seeds()[color]
                    .iter()
                    .map(move |index| index * lanes + lane)
            });
            for position in seeded {
                seed[position] = 1.0;
            }
            let outputs = prepared.program().lane_outputs();
            values.resize(lanes * outputs, 0.0);
            prepared.eval(
                y,
                p,
                t,
                RowEvalContext {
                    seed: Some(&seed),
                    ..context
                },
                &mut values,
            )?;
            for &(lane, offset, destination) in call.placements.iter() {
                out[destination] = values[lane * outputs + offset];
            }
        }
        Ok(())
    }
}
