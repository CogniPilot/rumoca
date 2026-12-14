//! Block order of the algebraic projection under execution reads.
//!
//! Structural analysis orders the blocks by value dependencies. Executing a
//! row reads more than its value does: one tensor program computes every lane
//! of `der(x[i]) = r[i]*(x[i] - uu[i])` and loads `uu` whole, so the row of
//! lane 1 also loads `uu[2]`. A block that reads a target of a later block
//! refuses the staged refresh schedule (`RefreshExecutionRefusal`) and marks
//! that block as invalidating an earlier one, and every refresh then projects
//! block by block. Where the later block does not depend on the reader, the
//! reader can simply run after it.

#[cfg(test)]
mod tests;

use std::borrow::Cow;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use rumoca_core::Span;
use rumoca_ir_solve::{
    AlgebraicProjectionBlock, ComputeBlock, ComputeNode, ImplicitRowTargets, IndexIntervals,
    LinearOp, ProjectionBlocks, ProjectionStage, ScalarProgramBlock, ScalarSlot, SolveProblem,
    StructuralPattern,
};

use crate::refresh_plan::CanonicalScalarProgramCatalog;
use crate::{EvalSolveError, to_scalar_program_block};

/// Reorder the algebraic projection blocks so the targets a block's execution
/// reads are produced before it. Value dependencies are execution reads too,
/// so the issued order stays a valid one; blocks keep their issued order unless
/// a read moves them. Blocks whose execution reads close a cycle are solved as
/// one coupled block (see `merge_execution_cycles`), so an order exists.
///
/// A declaration run moves as one native store. Its source, storage and lane
/// order stay bound together. A cycle through a run remains subject to the
/// refresh owner’s execution-order check.
///
/// Returns the rows of each coupled block a merged cycle created, so the
/// caller can tear exactly those blocks.
pub fn order_algebraic_projection_by_execution_reads(
    problem: &mut SolveProblem,
) -> Result<Vec<Vec<usize>>, EvalSolveError> {
    let plan = &problem.continuous.algebraic_projection_plan.blocks;
    let stages = plan.stages();
    if stages.len() < 2 {
        return Ok(Vec::new());
    }
    let source = ProjectionReadSource::new(&problem.continuous.implicit_rhs)?;
    let reads = program_reads(stages, &source)?;
    let read = |row| {
        let (program, offset) = source.output_position(row)?;
        reads.get(program)?.at(offset)
    };
    let merged = merge_execution_cycles(stages, read);
    let (stages, coupled_rows) = match &merged {
        Some(merged) => (merged.stages.as_slice(), merged.coupled_rows.clone()),
        None => (stages, Vec::new()),
    };
    let order = match execution_order(stages, read) {
        Some(order) => order,
        // No merged stage needs to move: every read outside a cycle the merge
        // left is already produced earlier, so the merged stages keep their
        // issued order. A cycle alone never gives `None`, since its waiting
        // stages keep their place while every other producer is hoisted.
        None if merged.is_some() => (0..stages.len()).collect(),
        None => return Ok(Vec::new()),
    };
    let shared_targets = problem
        .continuous
        .implicit_row_targets
        .shares_projection_owner(plan);
    let reordered = ProjectionBlocks::from_stages(
        order
            .into_iter()
            .map(|index| stages[index].clone())
            .collect(),
    )?;
    if shared_targets {
        problem.continuous.implicit_row_targets = ImplicitRowTargets::from_projection(&reordered);
    }
    problem.continuous.algebraic_projection_plan.blocks = reordered;
    Ok(coupled_rows)
}

/// Use canonical program placement for split scalar nodes. Only tensor
/// sources need the scalar evaluator boundary.
enum ProjectionReadSource<'a> {
    Block(Cow<'a, ScalarProgramBlock>),
    Catalog(CanonicalScalarProgramCatalog<'a>),
}

impl<'a> ProjectionReadSource<'a> {
    fn new(rhs: &'a ComputeBlock) -> Result<Self, EvalSolveError> {
        match rhs.nodes.as_slice() {
            [ComputeNode::ScalarPrograms(programs)] => Ok(Self::Block(Cow::Borrowed(programs))),
            nodes
                if nodes
                    .iter()
                    .all(|node| matches!(node, ComputeNode::ScalarPrograms(_))) =>
            {
                rhs.validate_shape_contract("algebraic projection reads")?;
                CanonicalScalarProgramCatalog::construct(rhs).map(Self::Catalog)
            }
            _ => Ok(Self::Block(Cow::Owned(to_scalar_program_block(rhs)?))),
        }
    }

    fn output_position(&self, row: usize) -> Option<(usize, usize)> {
        match self {
            Self::Block(block) => block.output_position(row),
            Self::Catalog(catalog) => catalog.output_position(row),
        }
    }

    fn program_count(&self) -> usize {
        match self {
            Self::Block(block) => block.programs().len(),
            Self::Catalog(catalog) => catalog.len(),
        }
    }

    fn program_with_span(&self, index: usize) -> (&[LinearOp], Option<Span>) {
        match self {
            Self::Block(block) => (&block.programs()[index], block.program_span(index)),
            Self::Catalog(catalog) => {
                let (program, span) = catalog.program_with_span(index);
                (program, Some(span))
            }
        }
    }
}

/// A native store executes all lanes together. Explicit row assignments own
/// one output's value dependencies and the obligations of its source program.
enum ExecutionReads {
    Whole(Arc<IndexIntervals>),
    Outputs(Vec<Arc<IndexIntervals>>),
}

impl ExecutionReads {
    fn at(&self, offset: usize) -> Option<&IndexIntervals> {
        match self {
            Self::Whole(reads) => Some(reads),
            Self::Outputs(outputs) => outputs.get(offset).map(AsRef::as_ref),
        }
    }
}

fn program_reads(
    stages: &[ProjectionStage],
    source: &ProjectionReadSource<'_>,
) -> Result<Vec<ExecutionReads>, EvalSolveError> {
    let ranged_programs = stages
        .iter()
        .filter_map(|stage| match stage {
            ProjectionStage::SingletonDeclarationRun {
                first_row, storage, ..
            } if storage.scalar_count > 0 => source
                .output_position(*first_row)
                .map(|(program, _)| program),
            _ => None,
        })
        .collect::<BTreeSet<_>>();
    (0..source.program_count())
        .map(|index| {
            let (program, span) = source.program_with_span(index);
            if ranged_programs.contains(&index) {
                StructuralPattern::derive_execution_y_dependency_ranges(program, span)
                    .map(ExecutionReads::Whole)
            } else {
                StructuralPattern::derive_output_execution_y_dependency_ranges(program, span)
                    .map(ExecutionReads::Outputs)
            }
            .map_err(|error| super::from_pattern_error(error, span))
        })
        .collect()
}

type StageIntervals = BTreeMap<usize, (usize, usize)>;

fn claim(intervals: &mut StageIntervals, start: usize, last: usize, owner: usize) -> Option<()> {
    if intervals
        .range(..=last)
        .next_back()
        .is_some_and(|(_, &(end, _))| end >= start)
    {
        return None;
    }
    intervals.insert(start, (last, owner));
    Some(())
}

/// A shared row or target retains the ordering that defines its first owner.
fn producer_intervals(stages: &[ProjectionStage]) -> Option<StageIntervals> {
    let mut producers = StageIntervals::new();
    let mut rows = StageIntervals::new();
    for (owner, stage) in stages.iter().enumerate() {
        match stage {
            ProjectionStage::Explicit(block) => {
                for &row in &block.rows {
                    claim(&mut rows, row, row, owner)?;
                }
                for &target in &block.y_indices {
                    claim(&mut producers, target, target, owner)?;
                }
            }
            ProjectionStage::SingletonAffineRun {
                first_row, target, ..
            } => {
                claim(
                    &mut rows,
                    *first_row,
                    first_row.checked_add(target.row_count() - 1)?,
                    owner,
                )?;
                for interval in target.intervals() {
                    claim(&mut producers, *interval.start(), *interval.end(), owner)?;
                }
            }
            ProjectionStage::SingletonDeclarationRun {
                first_row, storage, ..
            } => {
                if let ScalarSlot::Y { index, .. } = storage.base
                    && let Some(last) = storage.scalar_count.checked_sub(1)
                {
                    claim(&mut rows, *first_row, first_row.checked_add(last)?, owner)?;
                    claim(&mut producers, index, index.checked_add(last)?, owner)?;
                }
            }
        }
    }
    Some(producers)
}

/// Include every producer whose target interval intersects a source read.
fn include_read_producers(
    columns: &IndexIntervals,
    producers: &StageIntervals,
    needed: &mut BTreeSet<usize>,
) {
    for interval in columns.intervals() {
        let start = *interval.start();
        // A read can begin inside a producer's declaration run.
        if let Some((_, &(end, producer))) = producers.range(..start).next_back()
            && end >= start
        {
            needed.insert(producer);
        }
        needed.extend(
            producers
                .range(interval)
                .map(|(_, &(_, producer))| producer),
        );
    }
}

/// For each stage, the other stages that produce a target its execution reads.
fn stage_needs<'a>(
    stages: &[ProjectionStage],
    reads: impl Fn(usize) -> Option<&'a IndexIntervals>,
) -> Option<Vec<BTreeSet<usize>>> {
    let producers = producer_intervals(stages)?;
    let mut needs = Vec::with_capacity(stages.len());
    for (owner, stage) in stages.iter().enumerate() {
        let mut needed = BTreeSet::new();
        let mut include_row = |row: usize| {
            let columns = reads(row)?;
            include_read_producers(columns, &producers, &mut needed);
            Some(())
        };
        match stage {
            ProjectionStage::Explicit(block) => {
                block.rows.iter().copied().try_for_each(include_row)?
            }
            // All lanes of the declaration are issued by the same source
            // program; the projection source owns its complete read set.
            ProjectionStage::SingletonDeclarationRun {
                first_row, storage, ..
            } => {
                if storage.scalar_count != 0 {
                    include_row(*first_row)?;
                }
            }
            ProjectionStage::SingletonAffineRun {
                first_row, target, ..
            } => {
                let end = first_row.checked_add(target.row_count())?;
                (*first_row..end).try_for_each(include_row)?;
            }
        }
        needed.remove(&owner);
        needs.push(needed);
    }
    Some(needs)
}

fn execution_order<'a>(
    stages: &[ProjectionStage],
    reads: impl Fn(usize) -> Option<&'a IndexIntervals>,
) -> Option<Vec<usize>> {
    let needs = stage_needs(stages, reads)?;
    if needs
        .iter()
        .enumerate()
        .all(|(block, needed)| needed.iter().all(|&producer| producer < block))
    {
        return None;
    }
    let mut placed = vec![false; stages.len()];
    let mut order = Vec::with_capacity(stages.len());
    for block in 0..stages.len() {
        // Hoist the producers this block still waits for, each as soon as its
        // own reads are produced. What is left waiting is an execution cycle:
        // the block then keeps its issued place, which every dependency on an
        // earlier block already allows.
        while !placed[block] {
            let next = ready_producer(block, &needs, &placed).unwrap_or(block);
            placed[next] = true;
            order.push(next);
        }
    }
    order
        .iter()
        .enumerate()
        .any(|(position, &block)| position != block)
        .then_some(order)
}

/// The first block in issued order, among `block` and the unplaced producers
/// it waits for directly or through them, whose own producers are all placed.
fn ready_producer(block: usize, needs: &[BTreeSet<usize>], placed: &[bool]) -> Option<usize> {
    let mut reached = BTreeSet::from([block]);
    let mut pending = vec![block];
    let mut ready = None::<usize>;
    while let Some(waiting) = pending.pop() {
        let mut unmet = needs[waiting].iter().filter(|&&producer| !placed[producer]);
        if unmet.clone().next().is_none() {
            ready = Some(ready.map_or(waiting, |ready| ready.min(waiting)));
            continue;
        }
        pending.extend(unmet.by_ref().filter(|&&producer| reached.insert(producer)));
    }
    ready
}

/// The most declaration-run lanes one execution-read cycle may split.
///
/// Every split lane inherits its store's whole read set, so the split lanes of
/// one cycle can all need each other: n lanes can add n² edges to the
/// execution-read graph, whether they come from one run or many. Capping the
/// cycle's total at 64 bounds that at 4,096 edges per cycle. The runs that
/// close a cycle through a record-returning call are a record's fields
/// (Modelica.Fluid's RoomCO2 models: one run of 2 lanes per cycle), while a
/// fold over a carried array runs to hundreds or thousands of lanes
/// (rumoca-bind-wasm's fold_carry tests: 720 to 12,000), where splitting made
/// the pass quadratic and such a cycle keeps its issued order instead.
const MAX_SPLIT_LANES_PER_CYCLE: usize = 64;

/// Solve each execution-read cycle of stages as one coupled block.
///
/// A cycle exists only in execution reads: one row of a record-returning call
/// executes the whole call (Modelica.Media `setState_phX` reads `p`, `h` and
/// `Xi` to give `X`), while the block that produces `h` reads that row's
/// target. No order of the stages produces every read first, so the staged
/// refresh would be refused and every refresh would project block by block.
/// Solving the cycle's stages simultaneously is exact: it is the same system
/// of rows over the same targets, with Newton over their union instead of a
/// sequence that cannot be ordered. Stages outside a cycle are unchanged.
///
/// A declaration run in a cycle executes as one native store, so every lane
/// reads what the whole store reads ([`program_reads`]). Splitting the run
/// into one singleton stage per row therefore does not break the cycle; it
/// lets the lanes the cycle reads join its coupled block, where a run as one
/// stage could not. Each split lane inherits the whole read set, so the split
/// lanes of a cycle can all need each other, up to n² edges for n lanes: a
/// cycle's runs are split only when they hold at most
/// [`MAX_SPLIT_LANES_PER_CYCLE`] lanes together, and a cycle with more keeps
/// its issued order and refusal. A cycle with a stage carrying alternate
/// charts keeps the issued order and its refusal too, since its charts
/// re-partition only its own targets. Returns `None` when no cycle is merged.
fn merge_execution_cycles<'a>(
    stages: &[ProjectionStage],
    reads: impl Fn(usize) -> Option<&'a IndexIntervals> + Copy,
) -> Option<MergedStages> {
    let needs = stage_needs(stages, reads)?;
    let cycles = execution_cycles(&needs);
    if cycles.is_empty() {
        return None;
    }
    let run_lanes = |index: usize| match &stages[index] {
        ProjectionStage::SingletonDeclarationRun { storage, .. } => Some(storage.scalar_count),
        ProjectionStage::SingletonAffineRun { target, .. } => Some(target.row_count()),
        ProjectionStage::Explicit(_) => None,
    };
    // A cycle's runs are split only when their lanes together are few; a
    // cycle with more keeps its issued order and refusal, its runs unsplit.
    let splittable = |cycle: &BTreeSet<usize>| {
        cycle
            .iter()
            .filter_map(|&index| run_lanes(index))
            .sum::<usize>()
            <= MAX_SPLIT_LANES_PER_CYCLE
    };
    let in_cycle_run = |index: usize| {
        run_lanes(index).is_some()
            && cycles
                .iter()
                .any(|cycle| cycle.contains(&index) && splittable(cycle))
    };
    let (stages, split) = if (0..stages.len()).any(in_cycle_run) {
        let mut split = Vec::with_capacity(stages.len());
        for (index, stage) in stages.iter().enumerate() {
            match (in_cycle_run(index), split_run(stage)) {
                (true, Some(singletons)) => split.extend(singletons),
                _ => split.push(stage.clone()),
            }
        }
        (split, true)
    } else {
        (stages.to_vec(), false)
    };
    let needs = stage_needs(&stages, reads)?;
    let cycles = execution_cycles(&needs);
    let mergeable = |cycle: &BTreeSet<usize>| {
        cycle.iter().all(|&index| match &stages[index] {
            ProjectionStage::Explicit(block) => block.alternate_charts.is_empty(),
            _ => false,
        })
    };
    let cycles = cycles.into_iter().filter(mergeable).collect::<Vec<_>>();
    if cycles.is_empty() {
        return split.then_some(MergedStages {
            stages,
            coupled_rows: Vec::new(),
        });
    }
    let mut merged = MergedStages {
        stages: Vec::with_capacity(stages.len()),
        coupled_rows: Vec::with_capacity(cycles.len()),
    };
    for (index, stage) in stages.iter().enumerate() {
        match cycles.iter().find(|cycle| cycle.contains(&index)) {
            Some(cycle) if cycle.first() == Some(&index) => {
                let block = coupled_block(&stages, cycle);
                merged.coupled_rows.push(block.rows.clone());
                merged.stages.push(ProjectionStage::Explicit(block));
            }
            Some(_) => {}
            None => merged.stages.push(stage.clone()),
        }
    }
    Some(merged)
}

/// The stages after merging execution-read cycles, and the rows of each
/// coupled block the merge created (the blocks Solve then tears).
struct MergedStages {
    stages: Vec<ProjectionStage>,
    coupled_rows: Vec<Vec<usize>>,
}

/// The cycles (strongly connected sets of two or more stages) of the
/// execution-read graph, each as its stage indices, by an iterative Tarjan
/// search so a long chain of stages cannot exhaust the stack.
fn execution_cycles(needs: &[BTreeSet<usize>]) -> Vec<BTreeSet<usize>> {
    let mut search = CycleSearch::new(needs);
    for root in 0..needs.len() {
        if search.index[root] == CycleSearch::UNSEEN {
            search.run(root);
        }
    }
    search.cycles
}

struct CycleSearch<'a> {
    needs: &'a [BTreeSet<usize>],
    index: Vec<usize>,
    low: Vec<usize>,
    on_stack: Vec<bool>,
    stack: Vec<usize>,
    next: usize,
    cycles: Vec<BTreeSet<usize>>,
}

impl<'a> CycleSearch<'a> {
    const UNSEEN: usize = usize::MAX;

    fn new(needs: &'a [BTreeSet<usize>]) -> Self {
        Self {
            needs,
            index: vec![Self::UNSEEN; needs.len()],
            low: vec![0; needs.len()],
            on_stack: vec![false; needs.len()],
            stack: Vec::new(),
            next: 0,
            cycles: Vec::new(),
        }
    }

    fn open(&mut self, stage: usize) {
        self.index[stage] = self.next;
        self.low[stage] = self.next;
        self.next += 1;
        self.stack.push(stage);
        self.on_stack[stage] = true;
    }

    fn run(&mut self, root: usize) {
        self.open(root);
        let mut frames = vec![(root, self.needs[root].iter())];
        while let Some((stage, producers)) = frames.last_mut() {
            let stage = *stage;
            match producers.next() {
                Some(&producer) if self.index[producer] == Self::UNSEEN => {
                    self.open(producer);
                    frames.push((producer, self.needs[producer].iter()));
                }
                Some(&producer) if self.on_stack[producer] => {
                    self.low[stage] = self.low[stage].min(self.index[producer]);
                }
                Some(_) => {}
                None => {
                    frames.pop();
                    self.finish(stage, frames.last().map(|(parent, _)| *parent));
                }
            }
        }
    }

    /// Every producer of `stage` is explored: pass its low link to the stage
    /// that reached it, and close its set if it roots one.
    fn finish(&mut self, stage: usize, parent: Option<usize>) {
        if let Some(parent) = parent {
            self.low[parent] = self.low[parent].min(self.low[stage]);
        }
        self.close(stage);
    }

    /// A stage whose low link is its own index roots one strongly connected
    /// set: everything above it on the stack.
    fn close(&mut self, stage: usize) {
        if self.low[stage] != self.index[stage] {
            return;
        }
        let mut cycle = BTreeSet::new();
        while let Some(member) = self.stack.pop() {
            self.on_stack[member] = false;
            cycle.insert(member);
            if member == stage {
                break;
            }
        }
        if cycle.len() > 1 {
            self.cycles.push(cycle);
        }
    }
}

/// One singleton stage per row of a declaration run over `y` storage.
fn split_run(stage: &ProjectionStage) -> Option<Vec<ProjectionStage>> {
    let count = match stage {
        ProjectionStage::SingletonDeclarationRun { storage, .. } => storage.scalar_count,
        ProjectionStage::SingletonAffineRun { target, .. } => target.row_count(),
        ProjectionStage::Explicit(_) => return None,
    };
    (0..count)
        .map(|lane| {
            stage
                .singleton_block_at(lane)
                .map(ProjectionStage::Explicit)
        })
        .collect()
}

/// The coupled block of one cycle: its stages' rows and targets in issued
/// order, solved by Newton over every unknown (no tearing).
fn coupled_block(stages: &[ProjectionStage], cycle: &BTreeSet<usize>) -> AlgebraicProjectionBlock {
    let mut rows = Vec::new();
    let mut y_indices = Vec::new();
    for &index in cycle {
        if let ProjectionStage::Explicit(block) = &stages[index] {
            rows.extend_from_slice(&block.rows);
            y_indices.extend_from_slice(&block.y_indices);
        }
    }
    AlgebraicProjectionBlock {
        rows,
        y_indices,
        tearing: None,
        alternate_charts: Vec::new(),
    }
}
