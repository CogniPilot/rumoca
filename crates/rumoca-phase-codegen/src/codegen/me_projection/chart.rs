//! Reduced-chart switching view of one generated component (SPEC_0040
//! STRUCT-T07 constraint-fold chart rows).
//!
//! A component whose reduced chart set carries executable alternates runs each
//! chart's refresh plans, projection blocks, and derivative kernel from the one
//! shared program table, selected by the active chart index. Chart zero is the
//! primary basis; the alternates follow in chart index order, skipping any
//! chart without a lowered plan, which is the order the linked kernel builds
//! its chart runtimes in (`dynamic_chart::build_reduced_charts`). Per chart,
//! this module records what the linked kernel reads at an accepted step and at
//! a basis change: the conditioning matrix over the chart's slope blocks (its
//! rows, columns, dependent positions, and every structurally nonzero entry
//! with the forward-Jacobian program that evaluates it) and the compiler-issued
//! state sources the transfer reads.

use std::borrow::Cow;

use rumoca_eval_solve::PreparedScalarProgramBlock;
use rumoca_ir_solve as solve;
use serde::Serialize;

use super::block::check_seed_loads;
use super::table::ProgramTable;
use crate::errors::CodegenError;

fn refuse(reason: &str) -> CodegenError {
    CodegenError::dae_preparation_failed(
        format!(
            "unsupported-feature:algebraic_projection: {reason}; the generated component \
             cannot reproduce the linked reduced-chart switch"
        ),
        None,
    )
}

/// `result`, refusing with `reason` and the underlying error when it failed.
fn refusing<T, E: std::fmt::Display>(
    result: Result<T, E>,
    reason: &str,
) -> Result<T, CodegenError> {
    match result {
        Ok(value) => Ok(value),
        Err(error) => Err(refuse(&format!("{reason}: {error}"))),
    }
}

/// One executable chart of a component, as the continuous system and
/// artifacts the linked kernel runs it with.
pub(super) struct ChartSystem<'a> {
    /// Index of the chart in the reduced chart set.
    pub(super) index: usize,
    pub(super) problem: Cow<'a, solve::SolveProblem>,
    pub(super) artifacts: Cow<'a, solve::SolveArtifacts>,
}

/// Whether the reduced chart set carries an executable alternate, so the
/// component switches charts.
pub(super) fn switches_charts(problem: &solve::SolveProblem) -> bool {
    problem
        .continuous
        .reduced_chart_set
        .charts
        .iter()
        .any(|chart| chart.plan.is_some())
}

/// The problem of one alternate chart: its carried plan spliced into the shared
/// problem skeleton (`dynamic_chart::alternate_chart_model`).
pub(super) fn alternate_problem(
    problem: &solve::SolveProblem,
    plan: &solve::ReducedChartPlan,
) -> solve::SolveProblem {
    let mut alternate = problem.clone();
    alternate.continuous = solve::ContinuousSolveSystem {
        implicit_rhs: plan.implicit_rhs.clone(),
        implicit_row_targets: plan.implicit_row_targets.clone(),
        algebraic_projection_plan: plan.algebraic_projection_plan.clone(),
        residual: plan.residual.clone(),
        manifold_residual: solve::ComputeBlock::default(),
        manifold_projection_plan: solve::AlgebraicProjectionPlan::default(),
        derivative_rhs: plan.derivative_rhs.clone(),
        refresh_owners: plan.refresh_owners.clone(),
        reduced_chart_set: solve::ReducedChartSet::default(),
        unlocalizable_guards: problem.continuous.unlocalizable_guards.clone(),
    };
    alternate
}

/// Every executable chart of a component, primary first.
pub(super) fn chart_systems<'a>(
    problem: &'a solve::SolveProblem,
    artifacts: &'a solve::SolveArtifacts,
) -> Vec<ChartSystem<'a>> {
    let mut systems = vec![ChartSystem {
        index: 0,
        problem: Cow::Borrowed(problem),
        artifacts: Cow::Borrowed(artifacts),
    }];
    if !switches_charts(problem) {
        return systems;
    }
    let charts = &problem.continuous.reduced_chart_set.charts;
    for (index, chart) in charts.iter().enumerate().skip(1) {
        let Some(plan) = &chart.plan else {
            continue;
        };
        let mut chart_artifacts = artifacts.clone();
        chart_artifacts.continuous = plan.artifacts.clone();
        systems.push(ChartSystem {
            index,
            problem: Cow::Owned(alternate_problem(problem, plan)),
            artifacts: Cow::Owned(chart_artifacts),
        });
    }
    systems
}

/// The sorted union of a chart's independent and dependent columns.
fn chart_columns(chart: &solve::ReducedChart) -> Vec<usize> {
    let mut columns = chart
        .independent_y_indices
        .iter()
        .chain(&chart.dependent_y_indices)
        .copied()
        .collect::<Vec<_>>();
    columns.sort_unstable();
    columns.dedup();
    columns
}

/// One chart's switching descriptor, in the field order of the C `RmcChart`.
#[derive(Serialize, Default)]
pub(super) struct ChartRecord {
    /// Conditioning matrix shape: slope rows by slope columns.
    nrows: usize,
    ncols: usize,
    /// Positions within the columns of the slope blocks' unknowns.
    ndep: usize,
    dep: usize,
    /// Structurally nonzero entries: (row, column, solver-Y seed column,
    /// forward-Jacobian function, output offset) per entry.
    nentries: usize,
    entries: usize,
    /// Offset of this chart's state sources in the common index pool.
    binding: usize,
    /// The chart's conditioning at construction: the primary's keep reference.
    trial_rcond: String,
    /// The nominal of each state while this chart is active.
    nominals: Vec<String>,
    jvp_max_outputs: usize,
}

impl ChartRecord {
    /// Workspace in doubles for one conditioning evaluation.
    pub(super) fn workspace(&self) -> usize {
        self.nrows * (self.ncols + self.ndep) + self.nrows.min(self.ndep) + 1 + self.jvp_max_outputs
    }
}

/// The owners one chart's record reads.
pub(super) struct ChartSources<'a> {
    pub(super) system: &'a ChartSystem<'a>,
    /// The primary's reduced chart set; an alternate's own problem carries none.
    pub(super) set: &'a solve::ReducedChartSet,
}

/// The switching descriptor of one chart.
pub(super) fn chart_record(
    sources: &ChartSources<'_>,
    scale: impl Fn(usize) -> f64,
    seed_len: usize,
    table: &mut ProgramTable,
) -> Result<ChartRecord, CodegenError> {
    let root = &sources.system.problem.continuous;
    let set = sources.set;
    let chart = set
        .charts
        .get(sources.system.index)
        .ok_or(refuse("a chart index is outside the reduced chart set"))?;
    let group = chart_columns(&set.charts[0]);
    if chart_columns(chart) != group {
        return Err(refuse("reduced charts span different coordinate groups"));
    }
    let (rows, cols, dependent) = slope_geometry(
        &root.algebraic_projection_plan,
        &chart.dependent_y_indices,
        &group,
    )?;
    let jvp_block = refusing(
        rumoca_eval_solve::to_scalar_program_block(
            &sources.system.artifacts.continuous.implicit_jacobian_v,
        ),
        "the implicit Jacobian does not scalarize",
    )?;
    let jvp = refusing(
        PreparedScalarProgramBlock::new(jvp_block.clone()),
        "the implicit Jacobian does not prepare",
    )?;
    let transfer = refusing(
        set.state_transfer(sources.system.index, &sources.system.problem.solve_layout),
        "invalid reduced state transfer",
    )?;
    let mut record = ChartRecord {
        binding: table.push(transfer.sources()),
        nominals: transfer
            .nominal_sources()
            .map(|index| format!("{:?}", scale(index)))
            .collect(),
        nrows: rows.len(),
        ncols: cols.len(),
        ndep: dependent.len(),
        dep: table.push(dependent),
        trial_rcond: format!("{:?}", chart.trial_rcond),
        ..ChartRecord::default()
    };
    record_entries(
        sources,
        (&jvp_block, &jvp),
        (&rows, &cols),
        seed_len,
        table,
        &mut record,
    )?;
    Ok(record)
}

/// Slope rows, conditioning columns, and the unknowns' positions among them.
type SlopeGeometry = (Vec<usize>, Vec<usize>, Vec<usize>);

/// The rows and unknowns of every projection block of a chart's plan that
/// reconstructs one of its folding coordinates, the sorted conditioning
/// columns (those unknowns plus the group columns), and the unknowns'
/// positions among them (`dynamic_chart::slope_geometry`).
fn slope_geometry(
    plan: &solve::AlgebraicProjectionPlan,
    dependent: &[usize],
    group: &[usize],
) -> Result<SlopeGeometry, CodegenError> {
    let blocks = plan
        .blocks
        .scalar_blocks()
        .iter()
        .filter(|block| block.y_indices.iter().any(|y| dependent.contains(y)))
        .collect::<Vec<_>>();
    if blocks.is_empty() {
        return Err(refuse(
            "a reduced chart has no reconstruction block for its dependent coordinate",
        ));
    }
    let rows = blocks
        .iter()
        .flat_map(|block| block.rows.iter().copied())
        .collect::<Vec<_>>();
    let unknowns = blocks
        .iter()
        .flat_map(|block| block.y_indices.iter().copied())
        .collect::<Vec<_>>();
    let mut cols = unknowns.iter().chain(group).copied().collect::<Vec<_>>();
    cols.sort_unstable();
    cols.dedup();
    let positions = unknowns
        .iter()
        .map(|unknown| cols.iter().position(|col| col == unknown))
        .collect::<Option<Vec<_>>>()
        .ok_or(refuse(
            "a slope unknown is outside the conditioning columns",
        ))?;
    Ok((rows, cols, positions))
}

/// Every conditioning entry the implicit pattern does not prove zero
/// (`refresh_projection.rs: folding_jacobian_entry`), with the row's
/// forward-Jacobian program over a unit seed of the entry's column.
fn record_entries(
    sources: &ChartSources<'_>,
    (jvp_block, jvp): (&solve::ScalarProgramBlock, &PreparedScalarProgramBlock),
    (rows, cols): (&[usize], &[usize]),
    seed_len: usize,
    table: &mut ProgramTable,
    record: &mut ChartRecord,
) -> Result<(), CodegenError> {
    let pattern = sources
        .system
        .artifacts
        .continuous
        .structural
        .implicit()
        .map(solve::JacobianStructure::pattern);
    let source = table.jvp_source(jvp_block);
    let mut entries = Vec::new();
    record.jvp_max_outputs = 1;
    for (r, &row) in rows.iter().enumerate() {
        let (program, offset) = jvp
            .row_output_position(row)
            .ok_or(refuse("a folding residual row has no scalar Jacobian view"))?;
        for (c, &col) in cols.iter().enumerate() {
            if pattern.is_some_and(|pattern| !pattern.contains(row as u32, col as u32)) {
                continue;
            }
            let function = table.jvp.intern((source, program), || {
                let operations = jvp_block.programs()[program].clone();
                check_seed_loads(row, &operations, seed_len, 1)?;
                let span = jvp_block
                    .program_span(program)
                    .ok_or(refuse("a folding Jacobian program has no provenance"))?;
                Ok((operations, span))
            })?;
            record.jvp_max_outputs = record.jvp_max_outputs.max(table.jvp.output_count(function));
            entries.extend([r, c, col, function, offset]);
        }
    }
    record.nentries = entries.len() / 5;
    record.entries = table.push(entries);
    Ok(())
}
