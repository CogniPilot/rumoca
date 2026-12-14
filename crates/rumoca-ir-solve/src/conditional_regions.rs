//! Shared executable bodies of conditionals with a closed capture frame.

use std::{
    collections::{HashMap, hash_map::Entry},
    hash::{Hash, Hasher},
    sync::Arc,
};

use serde::Serialize;

use crate::linear_op::OperationIdentity;
use crate::workspace_ranges::{WorkspaceLifetime, check_ranges};
use crate::{DiscreteSolveSystem, FunctionConditionalProgram, LinearOp, Reg};

/// A retained occurrence. The body content is interned separately, so a deeply
/// nested conditional is compared using its already established child identities.
#[derive(Debug)]
struct Occurrence(Arc<FunctionConditionalProgram>);

impl PartialEq for Occurrence {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

impl Eq for Occurrence {}

impl Hash for Occurrence {
    fn hash<H: Hasher>(&self, state: &mut H) {
        std::ptr::hash(Arc::as_ptr(&self.0), state);
    }
}

/// Exact body identity derived from the discrete pass. A call supplies its own
/// captures and result slots. Sharing a body neither caches its result nor
/// changes which branches execute or how an execution fault is reported.
#[derive(Debug, Default)]
pub struct ConditionalRegionCatalog {
    occurrences: HashMap<Occurrence, Option<usize>>,
    bodies: Vec<Arc<FunctionConditionalProgram>>,
}

/// Offsets in double cells from the outlined invocation's scratch base.
#[derive(Debug, Clone, Copy, Serialize)]
pub struct ConditionalWorkspace {
    result: usize,
    registers: usize,
    child: usize,
    extent: usize,
}

impl ConditionalWorkspace {
    #[must_use]
    pub const fn extent(&self) -> usize {
        self.extent
    }
}

/// Each outlined call uses the same base. Its checked extent already
/// includes any child that remains live alongside the caller.
#[derive(Debug)]
pub struct PlacedConditionalRegions {
    catalog: ConditionalRegionCatalog,
    workspaces: Vec<ConditionalWorkspace>,
}

impl PlacedConditionalRegions {
    pub fn prepare(
        discrete: &DiscreteSolveSystem,
        place: impl Fn(&[WorkspaceLifetime]) -> Option<(Vec<usize>, usize)>,
    ) -> Option<Self> {
        let catalog = ConditionalRegionCatalog::derive(discrete);
        let mut workspaces = Vec::with_capacity(catalog.bodies.len());
        for index in 0..catalog.bodies.len() {
            let lifetimes = catalog.workspace_request(index, &workspaces)?;
            let (offsets, extent) = place(&lifetimes)?;
            workspaces.push(catalog.check_workspace(index, &workspaces, &offsets, extent)?);
        }
        Some(Self {
            catalog,
            workspaces,
        })
    }

    pub fn extent(&self) -> usize {
        self.workspaces
            .iter()
            .map(ConditionalWorkspace::extent)
            .max()
            .unwrap_or(0)
    }

    pub fn bodies(
        &self,
    ) -> impl Iterator<Item = (&Arc<FunctionConditionalProgram>, ConditionalWorkspace)> {
        self.catalog
            .bodies()
            .iter()
            .zip(self.workspaces.iter().copied())
    }

    pub fn region_id(&self, program: &Arc<FunctionConditionalProgram>) -> Option<usize> {
        self.catalog.region_id(program)
    }
}

impl ConditionalRegionCatalog {
    /// A caller keeps its result and active arm register file live while a
    /// nested outlined conditional runs in its own slice.
    fn workspace_request(
        &self,
        index: usize,
        children: &[ConditionalWorkspace],
    ) -> Option<[WorkspaceLifetime; 3]> {
        if children.len() != index {
            return None;
        }
        let program = self.bodies.get(index)?;
        let mut regions = program
            .arms
            .iter()
            .flat_map(|arm| {
                [
                    (arm.condition_register_count, arm.condition.as_slice()),
                    (arm.result_register_count, arm.result.as_slice()),
                ]
            })
            .chain(std::iter::once((
                program.fallback_register_count,
                program.fallback.as_slice(),
            )));
        let (registers, child) = regions.try_fold(
            (1usize, 0usize),
            |(registers, child), (count, operations)| {
                Some((
                    registers.max(count),
                    child.max(self.child_extent(children, operations)?),
                ))
            },
        )?;
        Some(
            [program.result_count.max(1), registers, child].map(|width| WorkspaceLifetime {
                width,
                first: 0,
                last: 0,
            }),
        )
    }

    fn check_workspace(
        &self,
        index: usize,
        children: &[ConditionalWorkspace],
        offsets: &[usize],
        extent: usize,
    ) -> Option<ConditionalWorkspace> {
        let lifetimes = self.workspace_request(index, children)?;
        check_ranges(&lifetimes, offsets, extent)?;
        let &[result, registers, child] = offsets else {
            return None;
        };
        Some(ConditionalWorkspace {
            result,
            registers,
            child,
            extent,
        })
    }

    fn child_extent(
        &self,
        layouts: &[ConditionalWorkspace],
        operations: &[LinearOp],
    ) -> Option<usize> {
        operations.iter().try_fold(0, |largest, operation| {
            if let LinearOp::FunctionConditional { program, .. } = operation {
                Some(largest.max(layouts.get(self.region_id(program)?)?.extent))
            } else {
                Some(largest)
            }
        })
    }

    pub fn derive(discrete: &DiscreteSolveSystem) -> Self {
        let programs = discrete.rhs.programs().iter().map(Vec::as_slice).chain(
            discrete
                .guarded_assignments
                .iter()
                .map(|owner| owner.program()),
        );
        Self::derive_programs(programs)
    }

    fn derive_programs<'a>(programs: impl Iterator<Item = &'a [LinearOp]>) -> Self {
        let mut catalog = Self::default();
        let mut interned = HashMap::new();
        for op in programs.flatten() {
            if let LinearOp::FunctionConditional { program, .. } = op {
                catalog.intern(program, &mut interned);
            }
        }
        catalog
    }

    /// Callees precede their users. Identifier order is source traversal order.
    pub fn bodies(&self) -> &[Arc<FunctionConditionalProgram>] {
        &self.bodies
    }

    pub fn region_id(&self, program: &Arc<FunctionConditionalProgram>) -> Option<usize> {
        self.occurrences
            .get(&Occurrence(Arc::clone(program)))
            .copied()
            .flatten()
    }

    fn intern(
        &mut self,
        program: &Arc<FunctionConditionalProgram>,
        interned: &mut HashMap<BodyKey, usize>,
    ) -> Option<usize> {
        let occurrence = Occurrence(Arc::clone(program));
        if let Some(existing) = self.occurrences.get(&occurrence) {
            return *existing;
        }
        let id = self
            .body_key(program, interned)
            .map(|key| match interned.entry(key) {
                Entry::Occupied(entry) => *entry.get(),
                Entry::Vacant(entry) => {
                    let id = self.bodies.len();
                    self.bodies.push(Arc::clone(program));
                    *entry.insert(id)
                }
            });
        self.occurrences.insert(occurrence, id);
        id
    }

    fn body_key(
        &mut self,
        program: &FunctionConditionalProgram,
        interned: &mut HashMap<BodyKey, usize>,
    ) -> Option<BodyKey> {
        let mut regions = Vec::with_capacity(program.arms.len() * 2 + 1);
        for arm in program.arms.iter() {
            regions.push(self.region_key(
                arm.condition_register_count,
                &arm.condition,
                interned,
            )?);
            regions.push(self.region_key(arm.result_register_count, &arm.result, interned)?);
        }
        regions.push(self.region_key(
            program.fallback_register_count,
            &program.fallback,
            interned,
        )?);
        Some(BodyKey {
            capture_count: program.capture_count,
            target_widths: program.target_widths.clone(),
            result_count: program.result_count,
            regions,
        })
    }

    fn region_key(
        &mut self,
        register_count: usize,
        ops: &[LinearOp],
        interned: &mut HashMap<BodyKey, usize>,
    ) -> Option<RegionKey> {
        let mut steps = Vec::new();
        let mut ordinary_begin = 0;
        for (index, op) in ops.iter().enumerate() {
            if let LinearOp::FunctionConditional {
                program,
                dst_start,
                capture_start,
            } = op
            {
                append_ordinary(&mut steps, &ops[ordinary_begin..index])?;
                steps.push(RegionStep::Conditional {
                    region: self.intern(program, interned)?,
                    dst_start: *dst_start,
                    capture_start: *capture_start,
                });
                ordinary_begin = index + 1;
            } else if !closed_in_conditional(op) {
                return None;
            }
        }
        append_ordinary(&mut steps, &ops[ordinary_begin..])?;
        Some(RegionKey {
            register_count,
            steps,
        })
    }
}

#[derive(PartialEq, Eq, Hash)]
struct BodyKey {
    capture_count: usize,
    target_widths: Box<[usize]>,
    result_count: usize,
    regions: Vec<RegionKey>,
}

#[derive(PartialEq, Eq, Hash)]
struct RegionKey {
    register_count: usize,
    steps: Vec<RegionStep>,
}

#[derive(PartialEq, Eq, Hash)]
enum RegionStep {
    Ordinary(OperationIdentity),
    Conditional {
        region: usize,
        dst_start: Reg,
        capture_start: Reg,
    },
}

fn append_ordinary(steps: &mut Vec<RegionStep>, ops: &[LinearOp]) -> Option<()> {
    if !ops.is_empty() {
        steps.push(RegionStep::Ordinary(OperationIdentity::new(ops)?));
    }
    Some(())
}

// Admit the closed scalar and tensor operations. Loops and an AD seed frame
// have separate register/argument conventions and keep their own emission.
fn closed_in_conditional(op: &LinearOp) -> bool {
    use LinearOp::*;
    match op {
        Const { .. }
        | LoadTime { .. }
        | LoadY { .. }
        | LoadP { .. }
        | LoadIndexedP { .. }
        | LoadIndexedRegister { .. }
        | Move { .. }
        | LoadFunctionConditionalCapture { .. }
        | LoadFunctionConditionalCaptureRange { .. }
        | Unary { .. }
        | Binary { .. }
        | Compare { .. }
        | Select { .. }
        | LinearSolveComponent { .. }
        | DotProduct { .. }
        | MatrixMultiply { .. }
        | TensorBinary { .. }
        | TensorIntegerPower { .. }
        | TensorCross { .. }
        | TensorTranspose { .. }
        | TensorConcatenate { .. }
        | TensorUpdate { .. }
        | TensorFill { .. }
        | TensorIdentity { .. }
        | TableBounds { .. }
        | TableLookup { .. }
        | TableLookupSlope { .. }
        | TableNextEvent { .. }
        | RandomInitialState { .. }
        | RandomResult { .. }
        | RandomState { .. }
        | ImpureRandomInit { .. }
        | ImpureRandom { .. }
        | ImpureRandomInteger { .. }
        | PureCall { .. }
        | PureCallDirectional { .. }
        | PureCallObservation { .. }
        | StoreOutput { .. }
        | StoreOutputRange { .. } => true,
        TensorLoad { seed_start, .. } => seed_start.is_none(),
        _ => false,
    }
}

#[cfg(test)]
mod tests;
