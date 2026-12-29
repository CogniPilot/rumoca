//! Execution view of the MLS §8.6 initialization projection.
//!
//! The runtime settles initialization through
//! `SolveRuntime::settle_initialization_system`: the parameter bindings and
//! the initialization projection plan alternate until the bindings stop
//! changing. When a row role reads a reconstructed algebraic, every residual
//! row is evaluated on the settled coordinates (bindings plus the algebraic
//! refresh applied to a copy) along the settled tangent; otherwise on the
//! instance coordinates, where a one-row block first tries the row's own
//! isolation of its unknown and the Jacobian is the residual's partial
//! forward derivative. The generated
//! component runs the same loop through the shared kernel; this module reads
//! the checked initialization owner once and records its rows, blocks,
//! combined unknowns, and Jacobian patterns for the C initialization kernel.
//! Admission (`rumoca_ir_solve::fmi` C profile) has already refused every
//! initialization shape this view does not describe.

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use minijinja::Value;
use rumoca_eval_solve::{
    PreparedScalarProgramBlock, TargetIsolationProgram, to_scalar_program_projection,
};
use rumoca_ir_solve as solve;
use serde::Serialize;

use super::super::scalar_program_plan::{RegisterNumbering, ScalarProgramPlan};
use super::admission::InitAdmission;
use super::block::check_seed_loads;
use super::table::{FunctionFamily, ProgramTable};
use crate::errors::CodegenError;

/// One initialization block: pool offsets of its residual rows, combined
/// unknowns (a solver-Y index, or the solver length plus a parameter index),
/// per-row fallback and directly constrained coordinates (Y index plus one, zero for none),
/// per-row relaxation columns (the block column of the row's own target, `n`
/// for none), its compressed-row Jacobian pattern when one is issued, and,
/// for a one-row block on the instance coordinates, its row's isolation of
/// the unknown (`single`: zero when the row program has several outputs, the
/// unknown is a parameter, or the evaluator returns no isolated value, else
/// `SINGLE_OUTPUT_VALUE` or `SINGLE_ISOLATOR`, with the row function `row`
/// and the isolator `iso`).
#[derive(Serialize, Default)]
struct InitBlockRecord {
    n: usize,
    rows: usize,
    unknowns: usize,
    fallback: usize,
    constraint: usize,
    relax: usize,
    row_ptr: usize,
    col_idx: usize,
    pattern: bool,
    single: usize,
    row: usize,
    iso: usize,
}

impl InitBlockRecord {
    fn new(
        pool: &mut Vec<usize>,
        rows: &[usize],
        unknowns: Vec<usize>,
        row_target: impl Fn(usize) -> usize,
        constraints: &[Option<usize>],
    ) -> Self {
        let n = rows.len();
        let relax = rows.iter().map(|&row| {
            row_target(row)
                .checked_sub(1)
                .and_then(|target| unknowns.iter().position(|&unknown| unknown == target))
                .unwrap_or(n)
        });
        Self {
            n,
            rows: push(pool, rows.iter().copied()),
            relax: push(pool, relax),
            fallback: push(pool, rows.iter().map(|&row| row_target(row))),
            constraint: push(
                pool,
                rows.iter()
                    .map(|&row| constraints[row].map_or(0, |index| index + 1)),
            ),
            unknowns: push(pool, unknowns),
            ..Self::default()
        }
    }
}

/// The isolation is the row's own value, which does not read the unknown.
const SINGLE_OUTPUT_VALUE: usize = 1;
/// The isolation is an isolator program.
const SINGLE_ISOLATOR: usize = 2;

/// The single-output row programs and isolators of the one-row blocks, when
/// the rows are evaluated on the instance coordinates (`prepared`).
#[derive(Default)]
struct Singletons {
    prepared: Option<PreparedScalarProgramBlock>,
    rows: FunctionFamily<usize>,
    isolators: FunctionFamily<usize>,
}

impl Singletons {
    fn new(projection: &solve::ScalarProgramBlock, settled: bool) -> Result<Self, CodegenError> {
        let prepared = (!settled)
            .then(|| PreparedScalarProgramBlock::new(projection.clone()))
            .transpose()
            .map_err(|error| refuse(&error.to_string()))?;
        Ok(Self {
            prepared,
            ..Self::default()
        })
    }

    /// `InitialProjectionModel::eval_initial_target_value` on the instance
    /// coordinates for block `index`, when it has one row and a solver
    /// coordinate unknown (below `y_len`): the row's program when it has one
    /// output, isolated for that unknown.
    fn record(
        &mut self,
        (index, rows, y_len): (usize, &[usize], usize),
        pool: &[usize],
        record: &mut InitBlockRecord,
    ) -> Result<(), CodegenError> {
        let (Some(prepared), [row], [unknown]) = (&self.prepared, rows, unknowns_of(pool, record))
        else {
            return Ok(());
        };
        let (row, unknown) = (*row, *unknown);
        if unknown >= y_len {
            return Ok(());
        }
        let Some(program) = prepared.single_output_row_for_output_index(row) else {
            return Ok(());
        };
        let block = prepared.block();
        let span = block
            .program_span(program)
            .ok_or_else(|| refuse("an initialization row has no source provenance"))?;
        let single = match prepared.target_isolation_output_program(program, 0, unknown) {
            TargetIsolationProgram::Unavailable => return Ok(()),
            TargetIsolationProgram::OutputValue => SINGLE_OUTPUT_VALUE,
            TargetIsolationProgram::Isolator(operations) => {
                record.iso = self.isolators.intern(index, || Ok((operations, span)))?;
                SINGLE_ISOLATOR
            }
            TargetIsolationProgram::Unrepresentable => {
                return Err(refuse(
                    "an initialization row needs an isolation no scalar program reproduces",
                ));
            }
        };
        record.row = self
            .rows
            .intern(program, || Ok((block.programs()[program].clone(), span)))?;
        record.single = single;
        Ok(())
    }
}

fn refuse(reason: &str) -> CodegenError {
    CodegenError::dae_preparation_failed(
        format!("unsupported-feature:initialization: {reason}"),
        None,
    )
}

/// The initialization kernel's view, or `rows = 0` when the initialization
/// system is parameter bindings alone.
pub(super) fn initialization_value(
    (problem, artifacts, numbering): (
        &solve::SolveProblem,
        &solve::SolveArtifacts,
        RegisterNumbering,
    ),
    tangent: (&mut ProgramTable, &[(usize, usize)], usize),
) -> Result<(Value, usize, Option<InitAdmission>), CodegenError> {
    let init = &problem.initialization;
    let rows = init
        .residual()
        .len()
        .map_err(|error| refuse(&error.to_string()))?;
    if rows == 0 {
        return Ok((minijinja::context! { rows => 0 }, 0, None));
    }
    let seed_blocks = tangent.1;
    let y_len = problem.solve_layout.solver_scalar_count();
    if y_len != problem.layout.y_scalars() {
        return Err(refuse("the solver coordinates do not fill the Y storage"));
    }
    let projection = to_scalar_program_projection(init.residual())?.into_block();
    let constraints = rumoca_eval_solve::projection_policy::initial_coordinate_constraints(
        init,
        &artifacts.initialization.structural,
        &projection,
    );
    let settled = solve::fmi::initial_rows_read_settled_view(problem);
    let mut singletons = Singletons::new(&projection, settled)?;
    let residual = Value::from_object(ScalarProgramPlan::new(Arc::new(projection), numbering)?);
    let combined = |slot: solve::ScalarSlot| match slot {
        solve::ScalarSlot::Y { index, .. } if index < y_len => Ok(index),
        solve::ScalarSlot::P { index, .. } if index < problem.layout.p_scalars() => {
            Ok(y_len + index)
        }
        _ => Err(refuse(
            "an initialization unknown is outside the solver and parameter storage",
        )),
    };
    let row_target = |row: usize| match init.row_targets().get(row).copied().flatten() {
        Some(solve::ScalarSlot::Y { index, .. }) => index + 1,
        _ => 0,
    };
    let structures = artifacts.initialization.structural.projection();
    let mut pool = Vec::new();
    let mut blocks = Vec::with_capacity(init.projection_plan().blocks.len());
    let (mut max_n, mut unknown_count, mut max_unknown) = (1, 0, None);
    for (index, block) in init.projection_plan().blocks.iter().enumerate() {
        let n = block.rows.len();
        if n != block.unknowns.len() || block.rows.iter().any(|&row| row >= rows) {
            return Err(refuse(
                "an initialization block is not square over its residual",
            ));
        }
        let unknowns = block
            .unknowns
            .iter()
            .map(|&slot| combined(slot))
            .collect::<Result<Vec<_>, _>>()?;
        max_unknown = max_unknown.max(unknowns.iter().copied().max());
        let mut record =
            InitBlockRecord::new(&mut pool, &block.rows, unknowns, row_target, &constraints);
        record_pattern(&mut pool, structures.get(index), &mut record);
        singletons.record((index, &block.rows, y_len), &pool, &mut record)?;
        max_n = max_n.max(n);
        unknown_count += n;
        blocks.push(record);
    }
    let (nominal_indices, nominal_values) = parameter_nominals(init.projection_plan());
    let ((tangent, tangent_doubles, binding_updates), (delays, delay_doubles)) = (
        tangent_value(problem, artifacts, tangent, settled, &mut pool)?,
        delay_value(problem, numbering)?,
    );
    // The deepest initialization frame chain: the plan's parameter scales and
    // residual rows, one block's scaled Newton system with its dense factor
    // and SVD factors, the settled residual's saved coordinates, and slack.
    let doubles =
        y_len + 2 * problem.layout.p_scalars() + 5 * rows + 5 * max_n * max_n + 12 * max_n + 64;
    let doubles = doubles + tangent_doubles + delay_doubles;
    let pool = if pool.is_empty() { vec![0] } else { pool };
    let admission = init_admission(problem, settled, max_unknown, binding_updates, seed_blocks);
    Ok((
        minijinja::context! {
            rows => rows,
            residual => residual,
            y_len => y_len,
            blocks => Value::from_serialize(&blocks),
            pool => pool,
            unknown_count => unknown_count,
            row_targets => (0..rows).map(row_target).collect::<Vec<_>>(),
            sizes => 2 * max_n + 8 + super::matching_slots(max_n).ok_or_else(|| refuse("initialization matching extent overflow"))?,
            tangent => tangent,
            settled => settled,
            single_rows => singletons.rows.into_plan(numbering)?,
            single_isolators => singletons.isolators.into_plan(numbering)?,
            nominal_indices => nominal_indices,
            nominal_values => nominal_values,
            delays => delays,
        },
        doubles,
        Some(admission),
    ))
}

/// The facts of an initialization whose largest unknown slot is
/// `max_unknown` and whose tangent has `binding_updates` binding updates.
fn init_admission(
    problem: &solve::SolveProblem,
    settled: bool,
    max_unknown: Option<usize>,
    binding_updates: usize,
    seed_blocks: &[(usize, usize)],
) -> InitAdmission {
    let (states, y_len) = (
        problem.solve_layout.state_scalar_count(),
        problem.solve_layout.solver_scalar_count(),
    );
    InitAdmission {
        settled,
        publishes_parameter: max_unknown.is_some_and(|slot| slot >= y_len),
        publishes_non_state: max_unknown.is_some_and(|slot| slot >= states),
        refreshes_delays: !problem.events.delays.value_parameter_indices.is_empty(),
        binding_tangents: binding_updates > 0,
        tangent_blocks: seed_blocks.iter().map(|&(id, _)| id).collect(),
    }
}

/// The delay channels the initialization refreshes (MLS §3.7.2: `delay(u,
/// ...) = u` while initializing, `DelayRuntime::refresh` before any history
/// is committed): the source, delay-time and delay-max rows, one output per
/// channel, the parameter slot that holds each channel's delayed value, and
/// whether a row reads an algebraic, which it then reads on the algebraic
/// refresh (`refresh_initial_delay_values`); with the doubles one refresh
/// takes: the sources, delay times and maxima, and the saved coordinate.
fn delay_value(
    problem: &solve::SolveProblem,
    numbering: RegisterNumbering,
) -> Result<(Value, usize), CodegenError> {
    let delays = &problem.events.delays;
    let count = delays.value_parameter_indices.len();
    if count == 0 {
        return Ok((minijinja::context! { count => 0 }, 0));
    }
    let rows = |block: &solve::ScalarProgramBlock| {
        if block.stored_output_count() != count
            || block.output_indices().iter().any(|&output| output >= count)
        {
            return Err(refuse("delay rows are not aligned with their slots"));
        }
        Ok(Value::from_object(ScalarProgramPlan::new(
            Arc::new(block.clone()),
            numbering,
        )?))
    };
    Ok((
        minijinja::context! {
            count => count,
            source => rows(&delays.source_rhs)?,
            delay_time => rows(&delays.delay_time_rhs)?,
            delay_max => rows(&delays.delay_max_rhs)?,
            value_parameters => delays.value_parameter_indices.clone(),
            reads_algebraics => delays.reads_solver_slots_from(
                problem.solve_layout.state_scalar_count(),
                problem.solve_layout.solver_scalar_count(),
            ),
        },
        3 * count + problem.solve_layout.solver_scalar_count(),
    ))
}

/// Solve IR scales every `fixed = false` parameter unknown by its declared
/// nominal or, without one, by its start guess; only the nominals are data:
/// their P indices and values.
fn parameter_nominals(plan: &solve::InitializationProjectionPlan) -> (Vec<usize>, Vec<f64>) {
    plan.blocks
        .iter()
        .flat_map(|block| block.unknowns.iter().zip(&block.scales))
        .filter_map(|(unknown, scale)| match (*unknown, *scale) {
            (
                solve::ScalarSlot::P { index, .. },
                solve::InitializationUnknownScale::Nominal(value),
            ) => Some((index, value)),
            _ => None,
        })
        .unzip()
}

/// The block's issued compressed-row Jacobian pattern, when it is square
/// over the block.
fn record_pattern(
    pool: &mut Vec<usize>,
    structure: Option<&solve::ColoredJacobianStructure>,
    record: &mut InitBlockRecord,
) {
    let n = record.n;
    let Some(pattern) = structure
        .map(solve::ColoredJacobianStructure::pattern)
        .filter(|pattern| pattern.rows() as usize == n && pattern.columns() as usize == n)
    else {
        return;
    };
    let (mut row_ptr, mut col_idx) = (vec![0], Vec::new());
    for row in 0..n {
        pattern.visit_row_columns(row, &mut |column| col_idx.push(column));
        row_ptr.push(col_idx.len());
    }
    record.pattern = true;
    record.row_ptr = push(pool, row_ptr);
    record.col_idx = push(pool, col_idx);
}

/// The combined unknowns of `record`, already in the pool.
fn unknowns_of<'a>(pool: &'a [usize], record: &InitBlockRecord) -> &'a [usize] {
    &pool[record.unknowns..record.unknowns + record.n]
}

fn push(pool: &mut Vec<usize>, values: impl IntoIterator<Item = usize>) -> usize {
    let start = pool.len();
    pool.extend(values);
    start
}

/// Output position of every stored output of `block`: output index ->
/// (program, offset).
fn output_positions(block: &solve::ScalarProgramBlock) -> BTreeMap<usize, (usize, usize)> {
    let mut positions = BTreeMap::new();
    let mut ordinal = 0;
    for (program, ops) in block.programs().iter().enumerate() {
        for offset in 0..solve::ScalarProgramBlock::program_output_count(ops) {
            if let Some(&output) = block.output_indices().get(ordinal) {
                positions.insert(output, (program, offset));
            }
            ordinal += 1;
        }
    }
    positions
}

/// The JVP functions of one directional-derivative block over
/// `[solver-y | parameter]` seeds, interned into the component table.
struct JvpRows<'a> {
    block: &'a solve::ScalarProgramBlock,
    source: usize,
    positions: BTreeMap<usize, (usize, usize)>,
    seed_len: usize,
}

impl<'a> JvpRows<'a> {
    fn new(
        table: &mut ProgramTable,
        block: &'a solve::ScalarProgramBlock,
        seed_len: usize,
    ) -> Self {
        Self {
            source: table.jvp_source(block),
            positions: output_positions(block),
            block,
            seed_len,
        }
    }

    /// `(function, output offset)` of output `output`, and the function's
    /// output count.
    fn entry(
        &self,
        table: &mut ProgramTable,
        output: usize,
        what: &str,
    ) -> Result<([usize; 2], usize), CodegenError> {
        let Some(&(program, offset)) = self.positions.get(&output) else {
            return Err(refuse(&format!("{what} has no directional derivative")));
        };
        let block = self.block;
        let seed_len = self.seed_len;
        let function = table.jvp.intern((self.source, program), || {
            let operations = block.programs()[program].clone();
            check_seed_loads(0, &operations, seed_len, 1)?;
            match block.program_span(program) {
                Some(span) => Ok((operations, span)),
                None => Err(refuse(&format!("{what} has no source provenance"))),
            }
        })?;
        Ok(([function, offset], table.jvp.output_count(function)))
    }
}

/// The settled initialization tangent: the primary chart's complete algebraic
/// plan (`seed_blocks`, interned block ids in plan order) with each block
/// row's JVP over `[solver-y | parameter]` seeds, the update rows' JVP with
/// their combined targets (plus one, zero for none), and the residual rows'
/// JVP, all as pool offsets. Rows evaluated on the instance coordinates
/// (`settled` false) need the residual rows' JVP alone.
fn tangent_value(
    problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    (table, seed_blocks, seed_len): (&mut ProgramTable, &[(usize, usize)], usize),
    settled: bool,
    pool: &mut Vec<usize>,
) -> Result<(Value, usize, usize), CodegenError> {
    let init = &problem.initialization;
    let mut max_outputs = 1;
    let full = JvpRows::new(
        table,
        &artifacts.continuous.implicit_jacobian_v_scalar,
        seed_len,
    );
    let residual_block =
        rumoca_eval_solve::to_scalar_program_block(&artifacts.initialization.residual_jacobian_v)?;
    let cone = if settled {
        tangent_cone(problem, artifacts, seed_blocks, &residual_block)?
    } else {
        TangentCone {
            blocks: vec![false; seed_blocks.len()],
            updates: vec![false; init.update_targets().len()],
        }
    };
    let mut kept_blocks = Vec::with_capacity(seed_blocks.len());
    for (block, kept) in seed_blocks.iter().zip(&cone.blocks) {
        if *kept {
            kept_blocks.push(*block);
        }
    }
    let seed_blocks = kept_blocks;
    let seed_blocks = seed_blocks.as_slice();
    let mut rows = Vec::new();
    let mut nrows = 0;
    for &(_, canonical) in seed_blocks {
        let block = plan_block(problem, canonical)?;
        for &row in &block.rows {
            rows.extend(jvp_entry(
                table,
                &full,
                row,
                "an algebraic row",
                &mut max_outputs,
            )?);
            nrows += 1;
        }
    }
    let (updates, nupdates) = tangent_updates(
        problem,
        artifacts,
        (table, &cone.updates, seed_len),
        &mut max_outputs,
    )?;
    let residual_rows = JvpRows::new(table, &residual_block, seed_len);
    let count = init
        .residual()
        .len()
        .map_err(|error| refuse(&error.to_string()))?;
    let mut residual = Vec::with_capacity(2 * count);
    for row in 0..count {
        residual.extend(jvp_entry(
            table,
            &residual_rows,
            row,
            "an initialization residual row",
            &mut max_outputs,
        )?);
    }
    let max_n = seed_blocks
        .iter()
        .filter_map(|&(_, canonical)| {
            problem
                .continuous
                .algebraic_projection_plan
                .blocks
                .scalar_blocks()
                .get(canonical)
        })
        .map(|block| block.rows.len())
        .max()
        .unwrap_or(1);
    // The tangent frame: its seed and unit direction, update values, all plan
    // rows' residual and scales, one block's right-hand side, column,
    // Jacobian, dense matrix and factor, and one JVP output buffer.
    let doubles = 2 * seed_len
        + nupdates
        + 3 * nrows
        + 5 * max_n
        + 3 * max_n * max_n
        + max_outputs
        + count
        + 64;
    Ok((
        minijinja::context! {
            nblocks => seed_blocks.len(),
            blocks => push(pool, seed_blocks.iter().map(|&(id, _)| id)),
            rows => push(pool, rows),
            nrows => nrows,
            nupdates => nupdates,
            updates => push(pool, updates),
            residual => push(pool, residual),
            max_outputs => max_outputs,
            max_n => max_n,
        },
        doubles,
        nupdates,
    ))
}

/// Block `canonical` of the continuous algebraic plan.
fn plan_block(
    problem: &solve::SolveProblem,
    canonical: usize,
) -> Result<&solve::AlgebraicProjectionBlock, CodegenError> {
    match problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .get(canonical)
    {
        Some(block) => Ok(block),
        None => Err(refuse(
            "the algebraic plan names a block outside the projection",
        )),
    }
}

/// The seed indices (solver-Y, then parameters after `y_len`) each output of
/// `block` depends on, by output index.
/// A directional derivative whose seed reads cannot be derived is refused.
fn output_seed_reads(
    block: &solve::ScalarProgramBlock,
) -> Result<BTreeMap<usize, BTreeSet<usize>>, CodegenError> {
    let mut reads = BTreeMap::new();
    for (output, (program, offset)) in output_positions(block) {
        let outputs = solve::StructuralPattern::derive_output_seed_index_dependencies(
            &block.programs()[program],
            None,
        );
        let Some(output_reads) = outputs
            .ok()
            .and_then(|outputs| outputs.get(offset).cloned())
        else {
            return Err(refuse(
                "a directional derivative's seed reads are not derivable",
            ));
        };
        reads.insert(output, output_reads);
    }
    Ok(reads)
}

/// The part of the settled initialization tangent that can reach the
/// initialization residual: the plan blocks and update rows both reachable
/// from an initialization unknown and read, through the plan and the
/// bindings, by a residual row. Every other block's tangent is exactly zero or
/// unread, so its rows need no directional derivative.
struct TangentCone {
    blocks: Vec<bool>,
    updates: Vec<bool>,
}

fn meets(set: &BTreeSet<usize>, values: impl IntoIterator<Item = usize>) -> bool {
    values.into_iter().any(|value| set.contains(&value))
}

/// One pass of the forward closure from the initialization unknowns through the
/// bindings and the plan; whether it grew.
fn forward_pass(inputs: &ConeInputs<'_>, forward: &mut BTreeSet<usize>) -> bool {
    let before = forward.len();
    for (target, reads) in &inputs.updates {
        if let Some(target) = target
            && meets(forward, reads.iter().copied())
        {
            forward.insert(*target);
        }
    }
    for (unknowns, reads) in &inputs.blocks {
        if meets(forward, reads.iter().copied())
            || meets(&inputs.unknowns, unknowns.iter().copied())
        {
            forward.extend(unknowns.iter().copied());
        }
    }
    forward.len() != before
}

/// One pass of the backward closure from the residual rows' reads; whether it
/// grew.
fn backward_pass(inputs: &ConeInputs<'_>, backward: &mut BTreeSet<usize>) -> bool {
    let before = backward.len();
    for (unknowns, reads) in inputs.blocks.iter().rev() {
        if meets(backward, unknowns.iter().copied()) {
            backward.extend(reads.iter().copied());
        }
    }
    for (target, reads) in &inputs.updates {
        if let Some(target) = target
            && backward.contains(target)
        {
            backward.extend(reads.iter().copied());
        }
    }
    backward.len() != before
}

struct ConeInputs<'a> {
    unknowns: BTreeSet<usize>,
    residual_reads: BTreeSet<usize>,
    blocks: Vec<(&'a [usize], BTreeSet<usize>)>,
    updates: Vec<(Option<usize>, BTreeSet<usize>)>,
}

impl TangentCone {
    fn derive(inputs: &ConeInputs<'_>) -> Self {
        let mut forward = inputs.unknowns.clone();
        while forward_pass(inputs, &mut forward) {}
        let mut backward = inputs.residual_reads.clone();
        while backward_pass(inputs, &mut backward) {}
        let mut updates = Vec::with_capacity(inputs.updates.len());
        for (target, reads) in &inputs.updates {
            updates.push(match target {
                Some(target) => backward.contains(target) && meets(&forward, reads.iter().copied()),
                None => false,
            });
        }
        Self {
            blocks: inputs
                .blocks
                .iter()
                .map(|(unknowns, _)| {
                    meets(&forward, unknowns.iter().copied())
                        && meets(&backward, unknowns.iter().copied())
                })
                .collect(),
            updates,
        }
    }
}

/// The cone of the settled initialization tangent over the primary chart's
/// complete algebraic plan (`seed_blocks`).
fn tangent_cone(
    problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    seed_blocks: &[(usize, usize)],
    residual_block: &solve::ScalarProgramBlock,
) -> Result<TangentCone, CodegenError> {
    let init = &problem.initialization;
    let y_len = problem.solve_layout.solver_scalar_count();
    let combined = |slot: solve::ScalarSlot| match slot {
        solve::ScalarSlot::Y { index, .. } => Some(index),
        solve::ScalarSlot::P { index, .. } => Some(y_len + index),
        solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => None,
    };
    let row_reads = output_seed_reads(&artifacts.continuous.implicit_jacobian_v_scalar)?;
    let mut blocks = Vec::with_capacity(seed_blocks.len());
    for &(_, canonical) in seed_blocks {
        let block = plan_block(problem, canonical)?;
        let reads = block
            .rows
            .iter()
            .filter_map(|row| row_reads.get(row))
            .flatten()
            .copied()
            .collect();
        blocks.push((block.y_indices.as_slice(), reads));
    }
    let targets = init.update_targets();
    let update_reads = match &artifacts.initialization.update_jacobian_v {
        Some(block) => output_seed_reads(block)?,
        None if targets.is_empty() => BTreeMap::new(),
        None => {
            return Err(refuse(
                "an initialization update row has no directional derivative",
            ));
        }
    };
    let mut updates = Vec::with_capacity(targets.len());
    for (row, target) in targets.iter().enumerate() {
        let Some(reads) = update_reads.get(&row) else {
            return Err(refuse(
                "an initialization update row has no directional derivative",
            ));
        };
        updates.push((combined(*target), reads.clone()));
    }
    let residual_reads = output_seed_reads(residual_block)?
        .into_values()
        .flatten()
        .collect();
    let unknowns = init
        .projection_plan()
        .blocks
        .iter()
        .flat_map(|block| block.unknowns.iter().copied())
        .filter_map(combined)
        .collect();
    Ok(TangentCone::derive(&ConeInputs {
        unknowns,
        residual_reads,
        blocks,
        updates,
    }))
}

/// One JVP output's `(function, offset)` pool entry; `max_outputs` keeps the
/// widest function's output count.
fn jvp_entry(
    table: &mut ProgramTable,
    rows: &JvpRows<'_>,
    output: usize,
    what: &str,
    max_outputs: &mut usize,
) -> Result<[usize; 2], CodegenError> {
    let (entry, outputs) = rows.entry(table, output, what)?;
    *max_outputs = (*max_outputs).max(outputs);
    Ok(entry)
}

/// The kept update rows' `(function, offset, combined target + 1)` entries
/// and their count.
fn tangent_updates(
    problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    (table, kept, seed_len): (&mut ProgramTable, &[bool], usize),
    max_outputs: &mut usize,
) -> Result<(Vec<usize>, usize), CodegenError> {
    let y_len = problem.solve_layout.solver_scalar_count();
    let targets = problem.initialization.update_targets();
    let mut updates = Vec::new();
    if !kept.contains(&true) {
        return Ok((updates, 0));
    }
    // The cone keeps an update row only when its directional derivative
    // exists, so a kept row always has one.
    let Some(block) = artifacts.initialization.update_jacobian_v.as_ref() else {
        return Err(refuse(
            "an initialization update row has no directional derivative",
        ));
    };
    let update = JvpRows::new(table, block, seed_len);
    let mut count = 0;
    for (row, target) in targets.iter().enumerate() {
        if !kept[row] {
            continue;
        }
        count += 1;
        updates.extend(jvp_entry(
            table,
            &update,
            row,
            "an initialization update row",
            max_outputs,
        )?);
        updates.push(match *target {
            solve::ScalarSlot::Y { index, .. } => index + 1,
            solve::ScalarSlot::P { index, .. } => y_len + index + 1,
            solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => 0,
        });
    }
    Ok((updates, count))
}
