//! Certificates that evaluate a projection block's Jacobian from tangent
//! lanes: the reduced tear Jacobian of a torn block and the colored Jacobian
//! of a block solved whole. Beside them, the rows of a projection plan that
//! one evaluation of a directional program answers.

use super::{TangentLaneError, TangentLaneProgram};
use crate::linear_op::{program_effects::success_can_be_reused, seed_invariance::SeedReads};
use crate::{
    AlgebraicProjectionBlock, AlgebraicProjectionPlan, BlockTearing, LinearOp, MAX_TENSOR_LANES,
    ProgramOutputCatalog, ProjectionJacobianApplication, ScalarProgramBlock, StructuralPattern,
};
use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;
use std::sync::Arc;

/// Where one row's tangents come from: output `output` of lane program
/// `program` of the plan, or of JVP program `program` for a plan evaluated one
/// direction at a time.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct TangentRowSource {
    pub program: usize,
    pub output: usize,
}

/// One causal step of a torn block's tangent sweep.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TornTangentStep {
    /// Residual row solved for `target`.
    pub row: usize,
    /// Solver-Y index the step assigns.
    pub target: usize,
    /// The step's tangent is `-b / a`: `b` the row's tangent with the target
    /// held, `a` the coefficient of the target, taken from the last lane,
    /// which seeds the target alone.
    pub source: TangentRowSource,
    /// Tear columns whose tangents reach the step through the rows it reads.
    pub reached: Box<[usize]>,
    /// Steps answered by one evaluation of this step's program, counting
    /// itself; zero when an earlier step's evaluation answers it.
    pub group: usize,
}

/// One reduced residual row of a torn block.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TornTangentResidual {
    pub row: usize,
    pub source: TangentRowSource,
    /// Rows answered by one evaluation of this row's program, counting
    /// itself; zero when an earlier row's evaluation answers it.
    pub group: usize,
}

/// Reduced tear Jacobian of one torn block from tangents.
///
/// Lanes `0..tears` carry the tangents of the tear columns; the last lane
/// seeds a causal step's own target to obtain its coefficient. Each causal
/// step's tangent follows from the implicit function theorem on its row in
/// sweep order, reading earlier steps' tangents through the seeds, and the
/// reduced residual rows then give the Jacobian columns directly.
///
/// The lanes are evaluated together by multi-lane programs when every row's
/// JVP program widens and the lanes fit; otherwise the plan evaluates each lane
/// as its own direction through the rows' JVP programs, first every step's
/// coefficient and then one tear column at a time. Each lane equals its
/// one-direction evaluation, so both forms give the same Jacobian. A plan
/// refuses only a row with no JVP program.
#[derive(Clone, Debug, PartialEq)]
pub struct TornTangentPlan {
    tear_targets: Box<[usize]>,
    lanes: usize,
    /// Multi-lane programs; empty when the plan evaluates one direction at a
    /// time through the JVP programs.
    programs: Vec<TangentLaneProgram>,
    directional: bool,
    steps: Vec<TornTangentStep>,
    residuals: Vec<TornTangentResidual>,
}

/// Position of every stored output of `block`: output index -> (program, offset).
fn output_positions(block: &ScalarProgramBlock) -> BTreeMap<usize, (usize, usize)> {
    let mut positions = BTreeMap::new();
    let mut ordinal = 0;
    for (program, ops) in block.programs().iter().enumerate() {
        for offset in 0..ScalarProgramBlock::program_output_count(ops) {
            if let Some(&output) = block.output_indices().get(ordinal) {
                positions.insert(output, (program, offset));
            }
            ordinal += 1;
        }
    }
    positions
}

/// A row of a sweep: an output of `program` that the sweep assigns to
/// `target`, with the seeds the output depends on, `None` where they are not
/// known.
#[derive(Clone, Copy)]
pub(super) struct SweepRow<'a> {
    pub(super) program: usize,
    pub(super) target: usize,
    pub(super) reads: Option<&'a BTreeSet<usize>>,
}

/// The groups of consecutive rows that one evaluation answers, as the number
/// of rows of each group in order.
///
/// A row joins the rows before it when its program is theirs, its output
/// depends on none of their targets, and none of their outputs depends on
/// its target. Each row of a group then reads from one evaluation exactly
/// what its own evaluation reads at its turn: the sweep writes, between the
/// first row and it, only targets that it does not read. A row whose
/// dependencies are not known is a group of its own.
pub(super) fn sweep_groups<'a>(rows: impl IntoIterator<Item = SweepRow<'a>>) -> Vec<usize> {
    let mut groups = Vec::new();
    // The program of the last group while every row of it has known
    // dependencies, with the targets and the dependencies of its rows.
    let mut open = None;
    let mut targets = BTreeSet::new();
    let mut reads = BTreeSet::new();
    for row in rows {
        let joins = open == Some(row.program)
            && row.reads.is_some_and(|own| {
                !reads.contains(&row.target) && own.iter().all(|read| !targets.contains(read))
            });
        match groups.last_mut() {
            Some(group) if joins => *group += 1,
            _ => {
                groups.push(1);
                targets.clear();
                reads.clear();
            }
        }
        open = row.reads.map(|_| row.program);
        targets.insert(row.target);
        reads.extend(row.reads.into_iter().flatten().copied());
    }
    groups
}

/// Group consecutive causal steps of one program whose outputs depend on no
/// other group member's target ([`sweep_groups`]). One evaluation then
/// answers the group: the coefficient lane seeds every member's target and
/// each member's output reads only its own, and no member's tangent reaches
/// another member's output, so each member's lanes equal its own
/// evaluation's bit for bit.
fn group_steps(steps: &mut [TornTangentStep], dependencies: &[Option<BTreeSet<usize>>]) {
    let rows = steps
        .iter()
        .zip(dependencies)
        .map(|(step, reads)| SweepRow {
            program: step.source.program,
            target: step.target,
            reads: reads.as_ref(),
        });
    let mut start = 0;
    for group in sweep_groups(rows) {
        steps[start].group = group;
        for step in &mut steps[start + 1..start + group] {
            step.group = 0;
        }
        start += group;
    }
}

/// Group consecutive reduced rows of one program: they write no seed, so one
/// evaluation answers them all.
fn group_residuals(residuals: &mut [TornTangentResidual]) {
    let mut start = 0;
    while start < residuals.len() {
        let program = residuals[start].source.program;
        let end = residuals[start..]
            .iter()
            .position(|residual| residual.source.program != program)
            .map_or(residuals.len(), |offset| start + offset);
        residuals[start].group = end - start;
        for residual in &mut residuals[start + 1..end] {
            residual.group = 0;
        }
        start = end;
    }
}

impl ScalarProgramBlock {
    /// The seeds program `program` reads, ascending; `None` for one whose
    /// success cannot stand for a repetition at the same inputs.
    #[must_use]
    pub fn reusable_seed_reads(&self, program: usize) -> Option<Vec<usize>> {
        reusable_seed_reads(self.program(program)?)
    }
}

/// [`seed_reads`] of a program whose success stands for a repetition at the
/// same inputs; `None` for one that draws at random or may warn again.
pub(crate) fn reusable_seed_reads(program: &[LinearOp]) -> Option<Vec<usize>> {
    success_can_be_reused(program).then(|| seed_reads(program))
}

/// Seed indices a JVP program reads, ascending.
fn seed_reads(program: &[LinearOp]) -> Vec<usize> {
    let mut reads = Vec::new();
    collect_seed_reads(program, &mut reads);
    reads.sort_unstable();
    reads.dedup();
    reads
}

/// Seed reads of `program`, including those of its nested programs: a fold
/// update and each region of a function conditional read the same seeds.
fn collect_seed_reads(program: &[LinearOp], reads: &mut Vec<usize>) {
    for op in program {
        match op.seed_reads() {
            SeedReads::None => {}
            SeedReads::Range { start, count } => reads.extend(start..start + count),
            SeedReads::Fold(program) => {
                for region in program.regions() {
                    collect_seed_reads(region, reads);
                }
            }
            SeedReads::Conditional(program) => {
                for arm in &program.arms {
                    collect_seed_reads(&arm.condition, reads);
                    collect_seed_reads(&arm.result, reads);
                }
                collect_seed_reads(&program.fallback, reads);
            }
        }
    }
}

/// The exact per-output seed dependencies of the programs of a JVP block,
/// derived once for each program that is asked for.
struct OutputDependencies<'a> {
    jvp: &'a ScalarProgramBlock,
    /// `None` for a program whose dependencies are not derivable.
    derived: BTreeMap<usize, Option<Vec<BTreeSet<usize>>>>,
}

impl<'a> OutputDependencies<'a> {
    fn new(jvp: &'a ScalarProgramBlock) -> Self {
        Self {
            jvp,
            derived: BTreeMap::new(),
        }
    }

    /// The seeds output `output` of JVP program `program` depends on; `None`
    /// when not derivable.
    fn of(&mut self, program: usize, output: usize) -> Option<BTreeSet<usize>> {
        let jvp = self.jvp;
        self.derived
            .entry(program)
            .or_insert_with(|| {
                let ops = jvp.program(program)?;
                StructuralPattern::derive_output_seed_index_dependencies(ops, None).ok()
            })
            .as_ref()
            .and_then(|outputs| outputs.get(output).cloned())
    }
}

/// Lane programs built on demand, one per distinct source program; with
/// `directional`, the sources name the JVP programs themselves.
struct LanePrograms<'a> {
    jvp: &'a ScalarProgramBlock,
    lanes: usize,
    directional: bool,
    positions: BTreeMap<usize, (usize, usize)>,
    built: BTreeMap<usize, usize>,
    programs: Vec<TangentLaneProgram>,
    dependencies: OutputDependencies<'a>,
}

impl LanePrograms<'_> {
    /// The tangent source of implicit row `row` and the seeds its program
    /// reads; a row without a JVP program, or whose program does not widen,
    /// declines the plan.
    fn source(&mut self, row: usize) -> Result<(TangentRowSource, Vec<usize>), TangentLaneError> {
        let &(program, output) = self
            .positions
            .get(&row)
            .ok_or(TangentLaneError::NoTangent { row })?;
        let ops = &self.jvp.programs()[program];
        let reads = seed_reads(ops);
        if self.directional {
            return Ok((TangentRowSource { program, output }, reads));
        }
        let built = match self.built.get(&program) {
            Some(&built) => built,
            None => {
                self.programs
                    .push(TangentLaneProgram::replicate(ops, self.lanes)?);
                let built = self.programs.len() - 1;
                self.built.insert(program, built);
                built
            }
        };
        Ok((
            TangentRowSource {
                program: built,
                output,
            },
            reads,
        ))
    }
}

impl TornTangentPlan {
    /// Build the plan of `tearing` over the solver-Y JVP rows `jvp`, whose
    /// output `i` is the tangent of implicit row `i`: multi-lane when every
    /// program widens and the lanes fit, one direction at a time otherwise.
    pub fn derive(
        tearing: &BlockTearing,
        jvp: &ScalarProgramBlock,
    ) -> Result<Self, TangentLaneError> {
        let tears = tearing.tear_y_indices.len();
        if tears == 0 {
            return Err(TangentLaneError::LaneCount { lanes: 1 });
        }
        if tears + 1 < MAX_TENSOR_LANES {
            match Self::derive_form(tearing, jvp, false) {
                Err(TangentLaneError::NoTangent { row }) => {
                    return Err(TangentLaneError::NoTangent { row });
                }
                Err(_) => {}
                built => return built,
            }
        }
        Self::derive_form(tearing, jvp, true)
    }

    /// Build the one-direction form of the plan of `tearing`, for an evaluator
    /// whose one-direction JVP programs are cheaper than their lane widening.
    pub fn derive_directional(
        tearing: &BlockTearing,
        jvp: &ScalarProgramBlock,
    ) -> Result<Self, TangentLaneError> {
        if tearing.tear_y_indices.is_empty() {
            return Err(TangentLaneError::LaneCount { lanes: 1 });
        }
        Self::derive_form(tearing, jvp, true)
    }

    fn derive_form(
        tearing: &BlockTearing,
        jvp: &ScalarProgramBlock,
        directional: bool,
    ) -> Result<Self, TangentLaneError> {
        let lanes = tearing.tear_y_indices.len() + 1;
        let mut builder = LanePrograms {
            jvp,
            lanes,
            directional,
            positions: output_positions(jvp),
            built: BTreeMap::new(),
            programs: Vec::new(),
            dependencies: OutputDependencies::new(jvp),
        };
        let mut reached_by: BTreeMap<usize, Vec<usize>> = tearing
            .tear_y_indices
            .iter()
            .enumerate()
            .map(|(column, &target)| (target, vec![column]))
            .collect();
        let mut steps = Vec::with_capacity(tearing.causal_steps.len());
        let mut dependencies = Vec::with_capacity(tearing.causal_steps.len());
        for step in &tearing.causal_steps {
            let (source, reads) = builder.source(step.row)?;
            // A row that does not read its own target has no coefficient.
            if reads.binary_search(&step.y_index).is_err() {
                return Err(TangentLaneError::NoTangent { row: step.row });
            }
            let mut reached = reads
                .iter()
                .filter(|read| **read != step.y_index)
                .filter_map(|read| reached_by.get(read))
                .flatten()
                .copied()
                .collect::<Vec<_>>();
            reached.sort_unstable();
            reached.dedup();
            reached_by.insert(step.y_index, reached.clone());
            let &(program, output) = builder
                .positions
                .get(&step.row)
                .ok_or(TangentLaneError::NoTangent { row: step.row })?;
            dependencies.push(builder.dependencies.of(program, output));
            steps.push(TornTangentStep {
                row: step.row,
                target: step.y_index,
                source,
                reached: reached.into_boxed_slice(),
                group: 1,
            });
        }
        let mut residuals = tearing
            .residual_rows
            .iter()
            .map(|&row| {
                Ok(TornTangentResidual {
                    row,
                    source: builder.source(row)?.0,
                    group: 1,
                })
            })
            .collect::<Result<Vec<_>, TangentLaneError>>()?;
        group_steps(&mut steps, &dependencies);
        group_residuals(&mut residuals);
        Ok(Self {
            tear_targets: tearing.tear_y_indices.clone().into_boxed_slice(),
            lanes,
            programs: builder.programs,
            directional,
            steps,
            residuals,
        })
    }

    /// Whether the plan evaluates one direction at a time through the JVP
    /// programs instead of multi-lane programs.
    #[must_use]
    pub const fn directional(&self) -> bool {
        self.directional
    }

    /// Solver-Y index of each tear column.
    #[must_use]
    pub fn tear_targets(&self) -> &[usize] {
        &self.tear_targets
    }

    /// Lanes of every program: the tears plus the coefficient lane.
    #[must_use]
    pub const fn lanes(&self) -> usize {
        self.lanes
    }

    #[must_use]
    pub fn programs(&self) -> &[TangentLaneProgram] {
        &self.programs
    }

    #[must_use]
    pub fn steps(&self) -> &[TornTangentStep] {
        &self.steps
    }

    #[must_use]
    pub fn residuals(&self) -> &[TornTangentResidual] {
        &self.residuals
    }
}

/// Consecutive blocks of a declaration run whose directional rows one
/// evaluation of a JVP program answers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RunTangentGroup {
    blocks: Range<usize>,
    program: usize,
    outputs: Box<[usize]>,
}

impl RunTangentGroup {
    /// The JVP program whose one evaluation answers the group.
    #[must_use]
    pub const fn program(&self) -> usize {
        self.program
    }

    /// The output of [`Self::program`] that is the tangent of the row of
    /// issued block `block`; `None` for a block outside the group.
    #[must_use]
    pub fn output(&self, block: usize) -> Option<usize> {
        let member = block.checked_sub(self.blocks.start)?;
        self.outputs.get(member).copied()
    }
}

/// The directional rows of a projection plan's declaration runs from one
/// evaluation for each group of their blocks.
///
/// A declaration run issues one singleton block for each element of a
/// declaration, and a pass of a direction over the plan visits them in order:
/// it evaluates a block's row along the direction and then writes the
/// block's unknown into it. Consecutive blocks of a run form a group by the
/// rule of a torn block's causal steps ([`sweep_groups`]), a block's
/// row being the step's row and its unknown the step's target. One
/// evaluation of the group's program, when the pass reaches the group's
/// first block, then gives each block the bits its own evaluation gives at
/// its turn. A pass over some of the plan's blocks keeps the groups: what
/// holds for each pair of a group holds for the blocks the pass keeps.
///
/// A block joins a group only with one row and one unknown, and with a row
/// that exactly one output of the JVP rows answers, of a program whose
/// success stands for a repetition at the same inputs: a program that draws
/// at random or may warn again does so once for each of its evaluations.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RunTangentPlan {
    groups: Vec<RunTangentGroup>,
    /// The group of each issued block, aligned with the plan's blocks.
    group_of: Box<[Option<usize>]>,
}

/// A declaration run's block as a row of [`sweep_groups`].
struct RunRow {
    source: TangentRowSource,
    target: usize,
    /// The seeds the row's output depends on.
    reads: BTreeSet<usize>,
}

impl RunRow {
    /// The row of `block`; `None` for a block of several rows or unknowns,
    /// for a row that no single reusable output of the JVP rows answers,
    /// and for an output whose dependencies are not derivable.
    fn of(
        block: &AlgebraicProjectionBlock,
        outputs: &ProgramOutputCatalog,
        dependencies: &mut OutputDependencies<'_>,
    ) -> Option<Self> {
        let ([row], [target]) = (block.rows.as_slice(), block.y_indices.as_slice()) else {
            return None;
        };
        let (program, output, _) = outputs.output(*row)?;
        Some(Self {
            source: TangentRowSource { program, output },
            target: *target,
            reads: dependencies.of(program, output)?,
        })
    }
}

impl RunTangentPlan {
    /// Build the plan of `plan`'s declaration runs over the JVP rows `jvp`,
    /// whose output `i` is the tangent of implicit row `i`.
    #[must_use]
    pub fn derive(plan: &AlgebraicProjectionPlan, jvp: &ScalarProgramBlock) -> Self {
        let issued = plan.blocks.scalar_blocks();
        let outputs = ProgramOutputCatalog::with_effect_check(jvp, success_can_be_reused);
        let mut dependencies = OutputDependencies::new(jvp);
        let mut derived = Self {
            groups: Vec::new(),
            group_of: vec![None; issued.len()].into(),
        };
        for run in plan.blocks.declaration_runs() {
            // A block that is no row of the rule divides the run.
            let mut first = run.start;
            let rows = run
                .map(|block| RunRow::of(issued.get(block)?, &outputs, &mut dependencies))
                .collect::<Vec<_>>();
            for rows in rows.split(Option::is_none) {
                derived.group_rows(first, rows);
                first += rows.len() + 1;
            }
        }
        derived
    }

    /// Add the groups of `rows`, the rows of consecutive blocks from issued
    /// block `first`. A group of one block leaves it to its own evaluation.
    fn group_rows(&mut self, first: usize, rows: &[Option<RunRow>]) {
        let rows = rows.iter().flatten().collect::<Vec<_>>();
        let sweep = rows.iter().map(|row| SweepRow {
            program: row.source.program,
            target: row.target,
            reads: Some(&row.reads),
        });
        let mut start = 0;
        for group in sweep_groups(sweep) {
            let members = &rows[start..start + group];
            let blocks = first + start..first + start + group;
            start += group;
            let ([member, _, ..], Some(slots)) = (members, self.group_of.get_mut(blocks.clone()))
            else {
                continue;
            };
            slots.fill(Some(self.groups.len()));
            self.groups.push(RunTangentGroup {
                blocks,
                program: member.source.program,
                outputs: members.iter().map(|row| row.source.output).collect(),
            });
        }
    }

    /// The group of issued block `block` among [`Self::groups`]; `None` for
    /// a block that keeps its own evaluation.
    #[must_use]
    pub fn group_of(&self, block: usize) -> Option<usize> {
        *self.group_of.get(block)?
    }

    /// The groups, in plan order.
    #[must_use]
    pub fn groups(&self) -> &[RunTangentGroup] {
        &self.groups
    }
}

/// One multi-lane evaluation of a colored Jacobian application's program.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ColoredLaneCall {
    /// Lane program of the plan.
    pub program: usize,
    /// The color each lane seeds.
    pub colors: Box<[usize]>,
    /// `(lane, program output offset, destination offset)` of every value
    /// this evaluation places.
    pub placements: Box<[(usize, usize, usize)]>,
}

/// Every call of one application program, in first-use order: the colors
/// calling it and their `(lane, offset, destination)` placements.
struct ProgramUse {
    program: usize,
    colors: Vec<usize>,
    placements: Vec<(usize, usize, usize)>,
}

fn program_uses(application: &ProjectionJacobianApplication) -> Vec<ProgramUse> {
    let mut uses: Vec<ProgramUse> = Vec::new();
    let calls = application
        .colors()
        .iter()
        .enumerate()
        .flat_map(|(color, entry)| {
            entry
                .outputs()
                .programs()
                .iter()
                .map(move |call| (color, call))
        });
    for (color, call) in calls {
        let index = match uses
            .iter()
            .position(|entry| entry.program == call.program())
        {
            Some(index) => index,
            None => {
                uses.push(ProgramUse {
                    program: call.program(),
                    colors: Vec::new(),
                    placements: Vec::new(),
                });
                uses.len() - 1
            }
        };
        let entry = &mut uses[index];
        let lane = entry.colors.len();
        entry.colors.push(color);
        let placed = call.placements().iter();
        entry
            .placements
            .extend(placed.map(|&(offset, destination)| (lane, offset, destination)));
    }
    uses
}

/// A colored Jacobian application evaluated with one lane per color: each
/// distinct program of the application runs once with one lane for every
/// color that calls it, instead of once per color. Lane `j` of a call seeds
/// the seed indices of color `colors[j]`; each placement writes the value the
/// one-direction call of that color would write.
#[derive(Clone, Debug, PartialEq)]
pub struct ColoredTangentPlan {
    color_seeds: Box<[Box<[usize]>]>,
    programs: Vec<Arc<TangentLaneProgram>>,
    calls: Vec<ColoredLaneCall>,
    output_len: usize,
}

impl ColoredTangentPlan {
    /// Build the plan of an issued colored Jacobian application.
    pub fn derive(application: &ProjectionJacobianApplication) -> Result<Self, TangentLaneError> {
        Self::derive_sharing(application, &mut TangentLaneCatalog::default())
    }

    /// [`Self::derive`] for one of several applications over shared source
    /// programs: each source program is widened once per lane count into
    /// `catalog`, and every plan that calls it holds that one widening.
    pub fn derive_sharing(
        application: &ProjectionJacobianApplication,
        catalog: &mut TangentLaneCatalog,
    ) -> Result<Self, TangentLaneError> {
        let uses = program_uses(application);
        let mut programs = Vec::with_capacity(uses.len());
        let mut calls = Vec::with_capacity(uses.len());
        for ProgramUse {
            program,
            colors,
            placements,
        } in uses
        {
            if colors.len() >= MAX_TENSOR_LANES {
                return Err(TangentLaneError::LaneCount {
                    lanes: colors.len(),
                });
            }
            programs.push(catalog.widen(application.source(), program, colors.len())?);
            calls.push(ColoredLaneCall {
                program: programs.len() - 1,
                colors: colors.into_boxed_slice(),
                placements: placements.into_boxed_slice(),
            });
        }
        Ok(Self {
            color_seeds: application
                .colors()
                .iter()
                .map(|color| color.seed_indices().into())
                .collect(),
            programs,
            calls,
            output_len: application.output_len(),
        })
    }

    /// Seed indices of each color.
    #[must_use]
    pub fn color_seeds(&self) -> &[Box<[usize]>] {
        &self.color_seeds
    }

    #[must_use]
    pub fn programs(&self) -> &[Arc<TangentLaneProgram>] {
        &self.programs
    }

    #[must_use]
    pub fn calls(&self) -> &[ColoredLaneCall] {
        &self.calls
    }

    /// Length of the column-major output buffer the placements address.
    #[must_use]
    pub const fn output_len(&self) -> usize {
        self.output_len
    }
}

/// The widened lane programs of the source programs that several colored
/// applications share. A source program is a pure function of its program
/// storage, its index and the lane count, so one widening serves every
/// application whose source is a clone of the same construction.
#[derive(Default)]
pub struct TangentLaneCatalog {
    entries: Vec<CatalogEntry>,
}

struct CatalogEntry {
    source: ScalarProgramBlock,
    program: usize,
    lanes: usize,
    widened: Arc<TangentLaneProgram>,
}

impl TangentLaneCatalog {
    fn widen(
        &mut self,
        source: &ScalarProgramBlock,
        program: usize,
        lanes: usize,
    ) -> Result<Arc<TangentLaneProgram>, TangentLaneError> {
        if let Some(entry) = self.entries.iter().find(|entry| {
            entry.program == program
                && entry.lanes == lanes
                && entry.source.shares_programs_with(source)
        }) {
            return Ok(Arc::clone(&entry.widened));
        }
        let ops = source
            .programs()
            .get(program)
            .ok_or(TangentLaneError::Coloring {
                row: program,
                column: 0,
            })?;
        let widened = Arc::new(TangentLaneProgram::replicate(ops, lanes)?);
        self.entries.push(CatalogEntry {
            source: source.clone(),
            program,
            lanes,
            widened: Arc::clone(&widened),
        });
        Ok(widened)
    }
}
