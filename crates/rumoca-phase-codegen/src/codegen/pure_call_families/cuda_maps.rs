//! Bind the checked CUDA stages to the typed entries the renderer prints.

use std::{
    collections::{BTreeMap, BTreeSet},
    sync::Arc,
};

use rumoca_core::native_body::{NativeBody, PtxArithmetic};
use rumoca_ir_solve::{self as solve, SolveOperation as Op};
use rumoca_phase_schedule::{Group, schedule};
use rumoca_phase_solve::map_workers::{
    SolveMapCompletion, SolveMapInput, SolveMapStage, prepare_map_stages,
};
use serde::Serialize;
use serde_json::Value as Json;

use crate::CudaMapLaunch;

use super::{CodegenError, PureCallFamilies};

#[derive(Serialize)]
struct Entry<'table> {
    family: u32,
    workspace_bytes: usize,
    threads: u32,
    block_threads: u32,
    occupancy_waves: u32,
    #[serde(skip_serializing_if = "Option::is_none")]
    min_blocks_per_sm: Option<std::num::NonZeroU32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    unroll: Option<std::num::NonZeroU32>,
    stage: SolveMapStage<'table>,
}

#[derive(Debug, Serialize)]
pub(super) struct MapComposition {
    family: u32,
    stages: Vec<Invocation>,
    results: Vec<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    estimated_ns: Option<u64>,
}

#[derive(Debug, Serialize)]
struct Invocation {
    family: u32,
    inputs: Vec<SolveMapInput>,
}

// No call or effect may be elided other than this scalar native operation.
// In particular, a wrapper with a domain check or an assertion is ineligible.
fn scalar_rsqrt(owner: &solve::SolvePureCallOwner) -> bool {
    let [input, native, output] = owner.body().operations() else {
        return false;
    };
    let Op::Load { destination, slot } = input.operation() else {
        return false;
    };
    let Op::Native {
        body: NativeBody::Ptx(PtxArithmetic::ReciprocalSquareRoot),
        operands,
        destinations,
    } = native.operation()
    else {
        return false;
    };
    let Op::Store { slot: to, source } = output.operation() else {
        return false;
    };
    owner.inputs().len() == 1
        && owner.outputs().len() == 1
        && owner.body().slots()[slot.index()].storage() == solve::SolveStorageClass::Input
        && owner.body().slots()[to.index()].storage() == solve::SolveStorageClass::Output
        && operands.as_ref() == std::slice::from_ref(destination)
        && destinations.as_ref() == std::slice::from_ref(source)
}

// Match adjacent scalar max and native call. A short backwards walk admits
// a literal separated from the max by an input projection without searching
// an unbounded body. Only the actual SSA inputs can justify the bound.
fn clamped_rsqrt(
    body: &solve::TypedProgram,
    call: usize,
    table: &solve::SolvePureCallTable,
) -> bool {
    let ops = body.operations();
    let Op::Call {
        owner,
        arguments,
        destinations,
        ..
    } = ops[call].operation()
    else {
        return false;
    };
    let Op::Binary {
        operator: solve::SolveBinaryOperator::Max,
        destination,
        lhs,
        rhs,
    } = ops[call - 1].operation()
    else {
        return false;
    };
    if arguments.as_ref() != std::slice::from_ref(destination)
        || destinations.len() != 1
        || !scalar_rsqrt(&table.owners()[owner.index() as usize])
    {
        return false;
    }
    ops[..call - 1].iter().rev().take(8).any(|op| {
        let Op::Constant { destination, value } = op.operation() else {
            return false;
        };
        let solve::SolveValueKind::Real32(bits) = value.kind() else {
            return false;
        };
        let x = f32::from_bits(bits);
        (destination == lhs || destination == rhs) && x.is_normal() && x.is_sign_positive()
    })
}

// Use the body belonging to the actual emitted representative. A family
// alias or a pruned variant cannot establish a fact about this body.
fn mark_clamped_rsqrt(owner: &mut Json, table: &solve::SolvePureCallTable) {
    let Some(id) = owner["id"].as_u64().and_then(|id| usize::try_from(id).ok()) else {
        return;
    };
    let Some(source) = table.owners().get(id) else {
        return;
    };
    if owner.get("symbol").is_some() {
        return;
    }
    let body = source.body();
    let ops = &mut owner["body"]["operations"];
    for call in 1..body.operations().len() {
        if !clamped_rsqrt(body, call, table)
            || ops[call]["omitted"] == true
            || ops[call - 1]["omitted"] == true
        {
            continue;
        }
        ops[call - 1]["operation"]["cuda_positive_max"] = Json::Bool(true);
        ops[call]["operation"]["cuda_normal_rsqrt"] = Json::Bool(true);
    }
}

impl PureCallFamilies {
    pub(super) fn specialize_clamped_rsqrt(&mut self, table: &solve::SolvePureCallTable) {
        for owner in Arc::make_mut(&mut self.owners) {
            mark_clamped_rsqrt(owner, table);
        }
    }

    fn prepare_packed_sweeps(&mut self, scratch_bytes: u32) {
        if scratch_bytes == 0 {
            return;
        }
        for owner in Arc::make_mut(&mut self.owners) {
            let Some(values) = owner["packed_leaf"]["sweep"][1].as_u64() else {
                continue;
            };
            let cells = values.div_ceil(2);
            if cells <= u64::from(scratch_bytes / 8) {
                owner["warp_map_cells"] = Json::from(cells);
                owner["warp_sweep"] = owner["packed_leaf"]["sweep"][0].clone();
            }
        }
    }

    fn configure_cuda_launch(&mut self, launch: &CudaMapLaunch) -> Result<(), CodegenError> {
        launch.validate()?;
        self.cuda_inline_copy_bytes = launch.inline_copy_bytes;
        self.cuda_copy_unroll = launch.copy_unroll;
        self.cuda_scalarize_extent = launch.scalarize_extent;
        self.cuda_pullback.clone_from(&launch.pullback);
        // A target without a pair setting keeps the launch the constructor
        // gave: the default has one owner.
        if let Some(pair) = launch.pair {
            self.cuda_pair = pair;
        }
        Ok(())
    }

    pub(super) fn prepare_cuda_maps(
        &mut self,
        table: &solve::SolvePureCallTable,
        profile: &solve::SolveTargetProfile,
        frames: &solve::SpecializedFrames<'_>,
        launch: &CudaMapLaunch,
    ) -> Result<(), CodegenError> {
        self.configure_cuda_launch(launch)?;
        if launch.clamped_rsqrt {
            self.specialize_clamped_rsqrt(table);
        }
        if launch.min_points == 0 {
            return Ok(());
        }
        self.prepare_packed_sweeps(launch.warp_scratch_bytes);
        let (stages, compositions) = prepare_map_stages(table);
        if stages.is_empty() {
            return Ok(());
        }
        let mut exported = BTreeSet::new();
        let mut durations = BTreeMap::new();
        for stage in stages {
            if stage.points() < launch.min_points {
                continue;
            }
            let family = self.symbols[stage.owner().index() as usize];
            let Some(owner) = Arc::make_mut(&mut self.owners).iter_mut().find(|owner| {
                owner["id"].as_u64() == Some(family.into()) && owner.get("symbol").is_none()
            }) else {
                continue;
            };
            // A packed full-body replacement never prints the Map region.
            if owner.get("packed_leaf").is_some()
                || owner.get("device_gather").is_some()
                || owner["body"]["operations"][stage.operation()]["omitted"] == true
            {
                continue;
            }
            if let Some(plan) = warp_map(table, frames, &stage, profile, launch, self.local_budget)
            {
                owner["warp_map_cells"] = Json::from(plan.cells);
                owner["body"]["operations"][stage.operation()]["operation"]["warp_map"] =
                    serde_json::to_value(plan)
                        .map_err(|error| CodegenError::template(error.to_string()))?;
            }
            // External graph edges currently publish total stages directly.
            // The in-call join below can also replay an ordered fault.
            if stage.completion() != SolveMapCompletion::Infallible || !exported.insert(family) {
                continue;
            }
            let operation = &owner["body"]["operations"][stage.operation()];
            let local_body = fits_local_frame(
                stage.point(),
                u64::from(profile.select().local_budget_bytes()),
            )
            .then(|| operation["operation"]["body"].get("body"))
            .flatten();
            let workspace_bytes = map_workspace(table, frames, stage.point(), local_body.is_some())
                .ok_or_else(|| CodegenError::template("CUDA Map workspace has no finite bound"))?;
            if let Some(body) = local_body {
                self.cuda_map_bodies
                    .insert(family.to_string(), body.clone());
            }
            let timing = launch.select(family, stage.points())?;
            if let Some(cost) = timing {
                durations.insert(family, cost.duration_ns);
            }
            let entry = Entry {
                family,
                workspace_bytes,
                threads: launch.workers(stage.points(), timing),
                block_threads: timing.map_or(launch.block_threads, |t| t.block_threads),
                occupancy_waves: timing
                    .and_then(|t| t.occupancy_waves)
                    .unwrap_or(launch.occupancy_waves),
                min_blocks_per_sm: timing.and_then(|t| t.min_blocks_per_sm),
                unroll: timing.and_then(|t| t.unroll),
                stage,
            };
            self.cuda_maps.push(
                serde_json::to_value(entry)
                    .map_err(|error| CodegenError::template(error.to_string()))?,
            );
        }
        for composition in compositions {
            let family = self.symbols[composition.owner().index() as usize];
            let stages = composition
                .stages()
                .iter()
                .map(|stage| Invocation {
                    family: self.symbols[stage.owner().index() as usize],
                    inputs: stage.inputs().to_vec(),
                })
                .collect::<Vec<_>>();
            if stages.iter().all(|stage| exported.contains(&stage.family)) {
                self.cuda_map_compositions.push(MapComposition {
                    family,
                    estimated_ns: stages
                        .iter()
                        .all(|s| durations.contains_key(&s.family))
                        .then(|| composition_time(&stages, &durations))
                        .transpose()?,
                    stages,
                    results: composition.results().to_vec(),
                });
            }
        }
        Ok(())
    }
}

// Keep invocation identity even when a family appears more than once.
// The checked stage references are already in topological order.
fn composition_time(
    stages: &[Invocation],
    costs: &BTreeMap<u32, u64>,
) -> Result<u64, CodegenError> {
    let groups: Vec<_> = stages
        .iter()
        .map(|s| Group {
            resources: vec![()],
            duration_ns: costs.get(&s.family).copied(),
            predecessors: s
                .inputs
                .iter()
                .filter_map(|input| match input {
                    SolveMapInput::Argument(_) => None,
                    SolveMapInput::Stage(i) => Some(*i),
                })
                .collect(),
        })
        .collect();
    schedule(&groups)
        .map(|plan| plan.makespan_ns())
        .map_err(|error| CodegenError::template(error.to_string()))
}

#[derive(Serialize)]
struct WarpMap {
    stage_first: i64,
    points: u32,
    worker_workspace_bytes: u64,
    capture_offsets: Vec<u32>,
    capture_lengths: Vec<u32>,
    result_offset: u32,
    result_cells: u32,
    cells: u32,
}

fn warp_map(
    table: &solve::SolvePureCallTable,
    frames: &solve::SpecializedFrames<'_>,
    stage: &SolveMapStage<'_>,
    profile: &solve::SolveTargetProfile,
    launch: &CudaMapLaunch,
    local_array_budget: u64,
) -> Option<WarpMap> {
    let scratch_bytes = launch.warp_scratch_bytes;
    let local_budget = launch
        .warp_local_bytes
        .unwrap_or_else(|| profile.select().local_budget_bytes());
    let worker_workspace_bytes = table.host_workspace_bytes_for_calls(stage.point(), frames)?;
    let local_bytes = local_point_cells(stage.point(), local_array_budget)?
        .checked_mul(solve::TypedProgram::HOST_CELL_BYTES as u64)?
        .checked_add(worker_workspace_bytes)?;
    // Stage admission already proved the point body under portable arithmetic.
    // Both execution paths print that body's checked Real type and operation order.
    if profile.select().integer_deployment() != solve::SolveIntegerDeployment::Wide
        || scratch_bytes == 0
        || local_bytes > u64::from(local_budget)
    {
        return None;
    }
    let mut cells = u32::try_from(stage.inputs().len()).ok()?;
    let mut capture_offsets = Vec::with_capacity(stage.inputs().len());
    let mut capture_lengths = Vec::with_capacity(stage.inputs().len());
    for (_, ty) in stage.inputs() {
        capture_offsets.push(cells);
        capture_lengths.push(ty.scalar_count());
        cells = cells.checked_add(warp_scratch_cells(ty.element_type(), ty.scalar_count()))?;
    }
    let result_offset = cells;
    let result_cells = stage
        .points()
        .checked_mul(stage.point_result().scalar_count())?;
    cells = cells.checked_add(warp_scratch_cells(
        stage.point_result().element_type(),
        result_cells,
    ))?;
    if cells > scratch_bytes / solve::TypedProgram::HOST_CELL_BYTES as u32 {
        return None;
    }
    Some(WarpMap {
        stage_first: stage.first(),
        points: stage.points(),
        worker_workspace_bytes,
        capture_offsets,
        capture_lengths,
        result_offset,
        result_cells,
        cells,
    })
}

/// The pointer table and each array start on eight-byte boundaries. Arrays
/// themselves use the scalar widths printed by the NVPTX64 typed worker.
fn warp_scratch_cells(scalar: solve::SolveScalarType, count: u32) -> u32 {
    use solve::{SolveRealFormat, SolveScalarType};

    let per_cell = match scalar {
        SolveScalarType::Boolean => 8,
        SolveScalarType::Real {
            format: SolveRealFormat::Binary32,
        } => 2,
        SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
        }
        | SolveScalarType::Integer(_) => 1,
    };
    count.div_ceil(per_cell)
}

fn local_point_cells(program: &solve::TypedProgram, local_array_budget: u64) -> Option<u64> {
    if program.runtime_tensor_count() != 0 || !program.assigned_state_types().is_empty() {
        return None;
    }
    let entered = program.integer_intervals();
    let mut nested = 0;
    for (index, operation) in program.operations().iter().enumerate() {
        // The linked workspace excludes private arrays inside callees.
        // Keep the ordered entry when their per-worker bound is unknown.
        if local_array_budget > 0
            && matches!(operation.operation(), solve::SolveOperation::Call { .. })
        {
            return None;
        }
        for region in entered.regions(index)? {
            nested = nested.max(local_point_cells(region.program(), local_array_budget)?);
        }
    }
    Some(local_frame_cells(program).saturating_add(nested))
}

fn fits_local_frame(point: &solve::TypedProgram, budget: u64) -> bool {
    let intervals = point.integer_intervals();
    if point.runtime_tensor_count() != 0
        || !point.assigned_state_types().is_empty()
        || point.operations().iter().enumerate().any(|(index, _)| {
            intervals
                .regions(index)
                .is_none_or(|mut regions| regions.next().is_some())
        })
    {
        return false;
    }
    local_frame_cells(point).saturating_mul(solve::TypedProgram::HOST_CELL_BYTES as u64) <= budget
}

fn local_frame_cells(program: &solve::TypedProgram) -> u64 {
    use solve::{SolveRegisterPlacement, SolveSlotPlacement};

    let plan = program.storage_plan();
    let slots = plan.slots().iter().filter_map(|slot| match slot {
        SolveSlotPlacement::Frame { extent, .. } => Some(*extent),
        SolveSlotPlacement::Argument { .. } => None,
    });
    let registers = plan
        .registers()
        .iter()
        .filter_map(|register| match register {
            SolveRegisterPlacement::Frame { extent } => Some(*extent),
            SolveRegisterPlacement::View { .. } => None,
        });
    slots
        .chain(registers)
        .map(|cells| u64::from(cells.max(1)))
        .fold(0u64, u64::saturating_add)
}

fn map_workspace(
    table: &solve::SolvePureCallTable,
    frames: &solve::SpecializedFrames<'_>,
    program: &solve::TypedProgram,
    local: bool,
) -> Option<usize> {
    let own = if local {
        0
    } else {
        program.host_workspace_bytes()?
    };
    let callees = table.host_workspace_bytes_for_calls(program, frames)?;
    let total = usize::try_from(own.checked_add(callees)?).ok()?;
    Some(total.max(solve::TypedProgram::HOST_CELL_BYTES))
}

#[cfg(test)]
mod tests {
    use super::*;
    use solve::{SolveRealFormat, SolveScalarType};

    #[test]
    fn warp_scratch_keeps_native_arrays_aligned() {
        let binary32 = SolveScalarType::Real {
            format: SolveRealFormat::Binary32,
        };
        let binary64 = SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
        };
        assert_eq!(warp_scratch_cells(SolveScalarType::Boolean, 9), 2);
        assert_eq!(warp_scratch_cells(SolveScalarType::Boolean, 1734), 217);
        assert_eq!(warp_scratch_cells(binary32, 3), 2);
        assert_eq!(warp_scratch_cells(binary64, 3), 3);
    }
}
