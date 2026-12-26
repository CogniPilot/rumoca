//! Route only the invocation paths for which Solve proved the packed body.

use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;

use rayon::prelude::*;
use serde::Serialize;

use rumoca_ir_solve::{
    LinearOp, LinearOpSliceKind, SolveArtifacts, SolveDeviceArithmetic, SolveOperation,
    SolveProblem, SolvePureCallTable, SolveRealFormat, SolveTargetProfile, SolveVisitor,
};

use crate::literal_call_inputs::{
    IntegerVector, LiteralCallInputs, LiteralInputRegion, ScalarLiteralInputs,
};

use super::cholesky::{prove_blocked_solve, prove_column_solve};
use super::loop_program::LoopProgram;
use super::{
    CooperativeCudaFactor, GuardedUnilateralPrefix, LiteralGather, PackedAncestryFactor,
    PackedAncestrySolve, PackedFmaGather, PackedLowerAccumulation, PackedSubstitution,
    PackedSymmetricHostPlan, PackedSymmetricProduct, PanelCholeskyFactor, PassSchedule,
    RankOneUpdate,
};

#[derive(Debug, Serialize)]
#[serde(tag = "kind", content = "plan", rename_all = "snake_case")]
pub enum PackedHostLeaf {
    LoopProgram(LoopProgram),
    SymmetricProduct(PackedSymmetricHostPlan),
    PanelCholesky(PanelCholeskyFactor),
    RankOneUpdate(RankOneUpdate),
}

impl PackedHostLeaf {
    pub fn inputs(&self) -> &'static [usize] {
        match self {
            Self::LoopProgram(_) => &[],
            Self::SymmetricProduct(_) => &[0, 3],
            Self::PanelCholesky(_) => &[0, 1],
            Self::RankOneUpdate(_) => &[0, 1, 2],
        }
    }

    /// This leaf can seed a separate first result directly when the caller's
    /// frame supplies an issued private destination.
    pub fn accepts_private_result(&self) -> bool {
        match self {
            Self::SymmetricProduct(product) => product.requires_private_buffer(),
            Self::RankOneUpdate(_) => true,
            Self::LoopProgram(program) => program.direct_result,
            _ => false,
        }
    }
}

/// A call reached inside a sequence of checked regions. Ordinals refer to
/// the original operations and survive selection of output demand.
#[derive(Debug)]
pub struct PackedCallEdge {
    pub regions: Vec<(usize, LiteralInputRegion)>,
    pub operation: usize,
    pub callee: usize,
}

#[derive(Debug)]
pub struct PackedCallContext {
    pub owner: u32,
    pub edges: Vec<PackedCallEdge>,
    pub leaf: Option<PackedHostLeaf>,
    device_gather: Option<PackedFmaGather>,
    cooperative_factor: Option<CooperativeCudaFactor>,
    pub accumulations: BTreeMap<usize, PackedLowerAccumulation>,
    /// Pass schedules of the owner's top-level folds (SOLVE-C140), by
    /// operation ordinal.
    pub pass_schedules: BTreeMap<usize, PassSchedule>,
    literals: Vec<Option<IntegerVector>>,
}

impl PackedCallContext {
    /// The Binary32 gather proved for this exact literal invocation.
    pub const fn device_gather(&self) -> Option<&PackedFmaGather> {
        self.device_gather.as_ref()
    }

    /// A cooperative factor stage and its scalar fallback use this same context.
    pub const fn cooperative_factor(&self) -> Option<&CooperativeCudaFactor> {
        self.cooperative_factor.as_ref()
    }

    pub fn literal_inputs(&self) -> impl Iterator<Item = Option<&[i64]>> {
        self.literals.iter().map(Option::as_deref)
    }
}

#[derive(Debug, Default)]
pub struct PackedCallPaths {
    roots: BTreeMap<ScalarLiteralInputs, usize>,
    contexts: Vec<PackedCallContext>,
    body_sources: BTreeMap<u32, u32>,
    owner_leaves: BTreeMap<u32, PackedHostLeaf>,
    unilateral_prefixes: BTreeMap<u32, GuardedUnilateralPrefix>,
}

impl PackedCallPaths {
    pub fn root(&self, input: &ScalarLiteralInputs) -> Option<usize> {
        self.roots.get(input).copied()
    }

    pub fn context(&self, index: usize) -> Option<&PackedCallContext> {
        self.contexts.get(index)
    }

    /// The checked arithmetic for the exact owner and any of its host demands.
    pub fn owner_leaf(&self, owner: usize) -> Option<&PackedHostLeaf> {
        self.owner_leaves.get(&self.body_source(owner)?)
    }

    pub fn unilateral_prefix(&self, owner: usize) -> Option<&GuardedUnilateralPrefix> {
        self.unilateral_prefixes.get(&self.body_source(owner)?)
    }

    fn body_source(&self, owner: usize) -> Option<u32> {
        let owner = u32::try_from(owner).ok()?;
        Some(self.body_sources.get(&owner).copied().unwrap_or(owner))
    }
}

/// Ordered host leaves replace a call with its checked program in the same
/// Real format. Portable Binary64 admits every leaf. A Binary32 NVPTX target
/// admits the leaves whose proofs are generic over the format (the ancestry
/// factor and substitution); the other proofs refuse a Binary32 interface.
fn admits_host_leaves(target: &SolveTargetProfile, table: &SolvePureCallTable) -> bool {
    matches!(
        (target.device_arithmetic(), table.arithmetic().real_format()),
        (SolveDeviceArithmetic::Portable, SolveRealFormat::Binary64)
            | (SolveDeviceArithmetic::NvptxF32, SolveRealFormat::Binary32)
    )
}

pub fn prepare_packed_call_paths(
    table: &SolvePureCallTable,
    problem: &SolveProblem,
    artifacts: &SolveArtifacts,
    target: Option<&SolveTargetProfile>,
) -> PackedCallPaths {
    prepare_call_paths(table, problem, artifacts, target, true)
}

/// The packed leaves a CUDA thread can execute with its private frame.
pub fn prepare_cuda_packed_calls(
    table: &SolvePureCallTable,
    problem: &SolveProblem,
    artifacts: &SolveArtifacts,
    target: Option<&SolveTargetProfile>,
) -> PackedCallPaths {
    prepare_call_paths(table, problem, artifacts, target, false)
}

fn prepare_call_paths(
    table: &SolvePureCallTable,
    problem: &SolveProblem,
    artifacts: &SolveArtifacts,
    target: Option<&SolveTargetProfile>,
    collect_pass_schedules: bool,
) -> PackedCallPaths {
    let Some(target) = target else {
        return PackedCallPaths::default();
    };
    if !admits_host_leaves(target, table) {
        return PackedCallPaths::default();
    }
    let mut collector = Collector {
        table,
        target,
        collect_pass_schedules,
        paths: if collect_pass_schedules {
            prepare_packed_body_proofs(table)
        } else {
            prepare_cuda_body_proofs(table, target)
        },
        contexts: BTreeMap::new(),
        attempted: BTreeSet::new(),
        active: BTreeSet::new(),
    };
    let Ok(()) = collector.visit_solve_problem(problem);
    let Ok(()) = collector.visit_solve_artifacts(artifacts);
    collector.paths
}

/// A factor and solve proved on symbolic Real inputs has no literal
/// requirements. Publish it for direct callers and every result demand.
fn prepare_cuda_body_proofs(
    table: &SolvePureCallTable,
    target: &SolveTargetProfile,
) -> PackedCallPaths {
    let mut paths = PackedCallPaths::default();
    if target.device_arithmetic() != SolveDeviceArithmetic::NvptxF32 {
        return paths;
    }
    for owner in table.owners() {
        let id = owner.id();
        if let Some(source) = table.shared_body_source(id) {
            paths.body_sources.insert(id.index(), source.index());
            continue;
        }
        let result = prove_column_solve(table, id);
        if let Ok(plan) = result {
            paths
                .owner_leaves
                .insert(id.index(), PackedHostLeaf::LoopProgram(plan));
        }
    }
    paths
}

fn prepare_packed_body_proofs(table: &SolvePureCallTable) -> PackedCallPaths {
    let mut body_sources = BTreeMap::new();
    let mut bodies = Vec::new();
    for owner in table.owners() {
        let id = owner.id();
        if let Some(source) = table.shared_body_source(id) {
            body_sources.insert(id.index(), source.index());
        } else {
            bodies.push(id);
        }
    }
    // These proofs depend on the checked body and interface. Per-invocation
    // literal inputs and call routing still belong to Collector's contexts.
    let (owner_leaves, unilateral_prefixes) = rayon::join(
        || {
            bodies
                .par_iter()
                .filter_map(|&id| {
                    let leaf = prove_blocked_solve(table, id)
                        .map(PackedHostLeaf::LoopProgram)
                        .or_else(|_| {
                            PanelCholeskyFactor::prove(table, id).map(PackedHostLeaf::PanelCholesky)
                        })
                        .or_else(|_| {
                            RankOneUpdate::prove(table, id).map(PackedHostLeaf::RankOneUpdate)
                        })
                        .ok()?;
                    Some((id.index(), leaf))
                })
                .collect()
        },
        || {
            bodies
                .par_iter()
                .filter_map(|&id| {
                    let proof = GuardedUnilateralPrefix::prove(table, id).ok()?;
                    Some((id.index(), proof))
                })
                .collect()
        },
    );
    PackedCallPaths {
        body_sources,
        owner_leaves,
        unilateral_prefixes,
        ..PackedCallPaths::default()
    }
}

/// A callable packed gather for one issued literal-call context.
#[derive(Debug, Serialize)]
pub struct PackedGatherStage {
    owner: u32,
    context: usize,
    plan: PackedFmaGather,
}

/// Collect exactly the known invocation layouts for the selected CUDA arithmetic.
/// The same reaching-input and region traversal serves host and device proofs.
pub fn prepare_device_packed_gathers(
    table: &SolvePureCallTable,
    problem: &SolveProblem,
    artifacts: &SolveArtifacts,
    target: Option<&SolveTargetProfile>,
) -> Vec<PackedGatherStage> {
    let Some(target) = target else {
        return Vec::new();
    };
    if target.device_arithmetic() != SolveDeviceArithmetic::NvptxF32
        || table.arithmetic().real_format() != SolveRealFormat::Binary32
    {
        return Vec::new();
    }
    let mut collector = Collector {
        table,
        target,
        collect_pass_schedules: true,
        paths: PackedCallPaths::default(),
        contexts: BTreeMap::new(),
        attempted: BTreeSet::new(),
        active: BTreeSet::new(),
    };
    let Ok(()) = collector.visit_solve_problem(problem);
    let Ok(()) = collector.visit_solve_artifacts(artifacts);
    for owner in table.owners() {
        if let Some(entered) = LiteralCallInputs::entry(table, owner.id()) {
            collector.owner(&entered);
        }
    }
    collector
        .paths
        .contexts
        .into_iter()
        .enumerate()
        .filter_map(|(context, entered)| {
            Some(PackedGatherStage {
                owner: entered.owner,
                context,
                plan: entered.device_gather?,
            })
        })
        .collect()
}

type ContextKey = (u32, Vec<Option<IntegerVector>>, Vec<Option<bool>>);

struct Collector<'source> {
    table: &'source SolvePureCallTable,
    target: &'source SolveTargetProfile,
    collect_pass_schedules: bool,
    paths: PackedCallPaths,
    contexts: BTreeMap<ContextKey, Option<usize>>,
    attempted: BTreeSet<ScalarLiteralInputs>,
    active: BTreeSet<u32>,
}

impl SolveVisitor for Collector<'_> {
    type Error = Infallible;

    fn enter_linear_op_slice(
        &mut self,
        _: LinearOpSliceKind,
        row: &[LinearOp],
    ) -> Result<(), Infallible> {
        for (operation, inputs) in ScalarLiteralInputs::in_program(row) {
            self.visit_scalar_call(&row[operation], inputs);
        }
        Ok(())
    }
}

impl<'source> Collector<'source> {
    fn visit_scalar_call(&mut self, operation: &LinearOp, inputs: ScalarLiteralInputs) {
        if !self.attempted.insert(inputs.clone()) {
            return;
        }
        let LinearOp::PureCall { site, .. } = operation else {
            return;
        };
        if let Some(entered) = inputs.enter(self.table, site)
            && let Some(index) = self.owner(&entered)
        {
            self.paths.roots.insert(inputs, index);
        }
    }

    fn owner(&mut self, entered: &LiteralCallInputs<'source>) -> Option<usize> {
        let owner = entered.site().0.index();
        let key = (
            owner,
            entered.input_tables().to_vec(),
            entered.input_booleans().to_vec(),
        );
        if let Some(index) = self.contexts.get(&key) {
            return *index;
        }
        if !self.active.insert(owner) {
            return None;
        }
        let context = self.build_context(entered, owner);
        self.active.remove(&owner);
        let index = context.map(|context| {
            let index = self.paths.contexts.len();
            self.paths.contexts.push(context);
            index
        });
        self.contexts.insert(key, index);
        index
    }

    fn build_context(
        &mut self,
        entered: &LiteralCallInputs<'source>,
        owner: u32,
    ) -> Option<PackedCallContext> {
        let portable = self.target.device_arithmetic() == SolveDeviceArithmetic::Portable;
        let leaf = admits_host_leaves(self.target, self.table)
            .then(|| self.packed_leaf(entered))
            .flatten()
            .filter(|leaf| {
                self.collect_pass_schedules || matches!(leaf, PackedHostLeaf::LoopProgram(_))
            });
        let cooperative_factor = if self.target.tile_bytes() > 0
            && (!portable || !self.collect_pass_schedules)
            && matches!(&leaf, Some(PackedHostLeaf::LoopProgram(program)) if program.symbol_hint == "ancestry_factor")
        {
            CooperativeCudaFactor::prove(entered, self.target.tile_bytes())
        } else {
            None
        };
        let device_gather = (!portable)
            .then(|| PackedFmaGather::prove(entered).ok())
            .flatten();
        let mut edges = Vec::new();
        let mut accumulations = BTreeMap::new();
        let mut pass_schedules = BTreeMap::new();
        if leaf.is_none() && device_gather.is_none() {
            self.region(entered, &mut Vec::new(), &mut edges);
            if portable && self.collect_pass_schedules {
                accumulations = packed_accumulations(entered);
            } else if self.collect_pass_schedules {
                pass_schedules = super::prove_pass_schedules(entered);
            }
        }
        // The scalar bridge would validate and then convert every Integer
        // cell. Keep a literal-only entry when those passes exceed the
        // target's operation budget.
        let literal_checks = entered
            .input_tables()
            .iter()
            .flatten()
            .map(|cells| cells.len().saturating_mul(2))
            .fold(0usize, usize::saturating_add);
        (leaf.is_some()
            || device_gather.is_some()
            || !edges.is_empty()
            || !accumulations.is_empty()
            || !pass_schedules.is_empty()
            || literal_checks > self.target.max_unrolled_operations())
        .then(|| PackedCallContext {
            owner,
            edges,
            leaf,
            device_gather,
            cooperative_factor,
            accumulations,
            pass_schedules,
            literals: entered.input_tables().to_vec(),
        })
    }

    fn packed_leaf(&self, entered: &LiteralCallInputs<'source>) -> Option<PackedHostLeaf> {
        let owner = self.table.owner(entered.site().0)?;
        if entered.input_tables().iter().all(Option::is_none) {
            None
        } else {
            self.structured_leaf(entered, owner.inputs().len())
                .or_else(|| {
                    LiteralGather::prove(entered)
                        .ok()
                        .map(|proof| self.loop_leaf(proof.into_program()))
                })
        }
    }

    /// A loop program proved for this invocation, with its working buffers
    /// placed in the target's tile storage (SOLVE-C153).
    fn loop_leaf(&self, program: LoopProgram) -> PackedHostLeaf {
        PackedHostLeaf::LoopProgram(
            program.with_tile(self.target.tile_bytes(), self.target.tile_register_bytes()),
        )
    }

    fn structured_leaf(
        &self,
        entered: &LiteralCallInputs<'source>,
        inputs: usize,
    ) -> Option<PackedHostLeaf> {
        match inputs {
            3 => PackedAncestryFactor::prove(entered, self.target.max_unrolled_operations())
                .ok()
                .map(|proof| self.loop_leaf(proof.into_program())),
            4 => Some(PackedHostLeaf::SymmetricProduct(
                PackedSymmetricProduct::prove(entered)
                    .ok()?
                    .host_plan(self.target)?,
            )),
            5 => PackedSubstitution::prove(entered)
                .ok()
                .map(|proof| self.loop_leaf(proof.into_program()))
                .or_else(|| {
                    PackedAncestrySolve::prove(entered, self.target.max_unrolled_operations())
                        .ok()
                        .map(|proof| self.loop_leaf(proof.into_program()))
                }),
            _ => None,
        }
    }

    fn region(
        &mut self,
        entered: &LiteralCallInputs<'source>,
        path: &mut Vec<(usize, LiteralInputRegion)>,
        edges: &mut Vec<PackedCallEdge>,
    ) {
        for (operation, issued) in entered.site().1.operations().iter().enumerate() {
            if matches!(issued.operation(), SolveOperation::Call { .. })
                && let Some(callee) = entered.call(operation).and_then(|scope| self.owner(&scope))
            {
                edges.push(PackedCallEdge {
                    regions: path.clone(),
                    operation,
                    callee,
                });
            }
            let children = children(issued.operation())
                .into_iter()
                .filter_map(|kind| Some((kind, entered.region(operation, kind)?)));
            for (kind, child) in children {
                path.push((operation, kind));
                self.region(&child, path, edges);
                path.pop();
            }
        }
    }
}

fn packed_accumulations(
    entered: &LiteralCallInputs<'_>,
) -> BTreeMap<usize, PackedLowerAccumulation> {
    (0..entered.site().1.operations().len())
        .filter_map(|ordinal| Some((ordinal, PackedLowerAccumulation::prove(entered, ordinal)?)))
        .collect()
}

fn children(operation: &SolveOperation) -> Vec<LiteralInputRegion> {
    use LiteralInputRegion as R;
    use SolveOperation as O;
    match operation {
        O::Map { .. } => vec![R::Map],
        O::Fold { .. } => vec![R::FoldTransition, R::FoldContinuation],
        O::Conditional { else_ifs, .. } => std::iter::once(R::IfTrue)
            .chain((0..else_ifs.len()).map(R::ElseIf))
            .chain([R::Otherwise])
            .collect(),
        O::AssignedConditional { .. } => vec![R::IfTrue, R::Otherwise],
        _ => Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::packed_substitution::tests::symmetric_table;

    #[test]
    fn scalar_call_reaches_tables_constructed_in_a_typed_region() {
        let target = SolveTargetProfile::current_dense_host();
        for descending in [true, false] {
            let table = symmetric_table(descending, false);
            let mut row: Vec<_> = (0..9)
                .map(|dst| LinearOp::LoadY {
                    dst,
                    index: dst as usize,
                })
                .collect();
            let ordinal = row.len();
            row.push(LinearOp::PureCall {
                dst_start: 9,
                input_starts: Box::new([0, 6]),
                site: table.owners()[2].call_site(),
            });
            let mut collector = Collector {
                table: &table,
                target: &target,
                collect_pass_schedules: true,
                paths: PackedCallPaths::default(),
                contexts: BTreeMap::new(),
                attempted: BTreeSet::new(),
                active: BTreeSet::new(),
            };
            collector
                .visit_linear_op_slice(
                    LinearOpSliceKind::ScalarProgram {
                        program_index: 0,
                        span: None,
                    },
                    &row,
                )
                .unwrap();
            let keys = ScalarLiteralInputs::in_program(&row);
            let Some(context) = collector.paths.root(&keys[&ordinal]) else {
                assert!(
                    !descending,
                    "the local tables should admit the ordered kernel"
                );
                continue;
            };
            assert!(
                descending,
                "an incorrect accumulation order must refuse the route"
            );
            let root = collector.paths.context(context).unwrap();
            let [edge] = root.edges.as_slice() else {
                panic!("expected one packed call from the true arm");
            };
            assert!(matches!(
                edge.regions.as_slice(),
                [(_, LiteralInputRegion::IfTrue)]
            ));
            let leaf = collector.paths.context(edge.callee).unwrap();
            assert!(matches!(
                &leaf.leaf,
                Some(PackedHostLeaf::SymmetricProduct(_))
            ));
        }
    }
}
