//! Connect the resident actor to the compiled AgiBot observation and actuator refresh.

use super::{ACTIONS, ActorInputs, FEATURES, Result, THREADS, WORLDS, upload};
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUmodule, CUstream, CudaDriver, CudaKernelArgument,
    CudaKernelArgument::{Address, Float64, Unsigned},
    CudaKernelStage,
};
use std::{mem::size_of, path::Path};

struct Layout {
    y_stride: u32,
    p_stride: u32,
    workspace: u32,
    observation: u32,
    action: u32,
    effort: u32,
}

impl Layout {
    fn parse(values: &[u32]) -> Result<Self> {
        let &[y_stride, p_stride, workspace, observation, action, effort] = values else {
            return Err("expected six AgiBot policy signal layout values".into());
        };
        if observation
            .checked_add(FEATURES as u32)
            .is_none_or(|end| end > y_stride)
            || action
                .checked_add(ACTIONS as u32)
                .is_none_or(|end| end > p_stride)
            || effort
                .checked_add(ACTIONS as u32)
                .is_none_or(|end| end > y_stride)
        {
            return Err("policy signal coordinates exceed their per-world storage".into());
        }
        Ok(Self {
            y_stride,
            p_stride,
            workspace,
            observation,
            action,
            effort,
        })
    }
}

struct ModelBuffers {
    y: CUdeviceptr,
    p: CUdeviceptr,
    status: CUdeviceptr,
    workspace: CUdeviceptr,
}

impl ModelBuffers {
    fn allocate(driver: &CudaDriver, layout: &Layout) -> Result<Self> {
        let worlds = WORLDS as usize;
        Ok(Self {
            y: driver.alloc::<f64>(worlds * layout.y_stride as usize)?,
            p: driver.alloc::<f64>(worlds * layout.p_stride as usize)?,
            status: driver.alloc_bytes(worlds * size_of::<i32>())?,
            workspace: driver.alloc_bytes(worlds * (layout.workspace as usize).max(1))?,
        })
    }

    fn initialize(&self, driver: &CudaDriver, module: CUmodule, layout: &Layout) -> Result<()> {
        let attach = entry(driver, module, "typed_workspace_attach")?;
        let load = entry(driver, module, "load_starts_batch")?;
        let bind = [Address(self.workspace)];
        let starts = [
            Address(self.y),
            Address(self.p),
            Unsigned(layout.y_stride),
            Unsigned(layout.p_stride),
            Unsigned(WORLDS),
        ];
        let stages = [
            CudaKernelStage {
                function: attach,
                grid: [1; 3],
                block: [1; 3],
                shared_bytes: 0,
                arguments: &bind,
                predecessors: &[],
            },
            batched(load, &starts, WORLDS, &[0]),
        ];
        // The startup graph owns no device storage. Its allocations remain live for the replay.
        unsafe {
            driver
                .build_kernel_graph(&stages)?
                .enqueue(CUstream::null())
        }?;
        Ok(())
    }

    fn refresh_arguments(&self, layout: &Layout) -> [CudaKernelArgument; 7] {
        [
            Float64(0.0),
            Address(self.y),
            Address(self.p),
            Address(self.status),
            Unsigned(layout.y_stride),
            Unsigned(layout.p_stride),
            Unsigned(WORLDS),
        ]
    }
}

fn entry(driver: &CudaDriver, module: CUmodule, name: &str) -> Result<CUfunction> {
    Ok(driver.get_function(module, &format!("Agibot089PolicySignals_{name}"))?)
}

fn batched<'a>(
    function: CUfunction,
    arguments: &'a [CudaKernelArgument],
    count: u32,
    predecessors: &'a [usize],
) -> CudaKernelStage<'a> {
    CudaKernelStage {
        function,
        grid: [count.div_ceil(THREADS), 1, 1],
        block: [THREADS, 1, 1],
        shared_bytes: 0,
        arguments,
        predecessors,
    }
}

fn resident_replay(
    driver: &CudaDriver,
    actor: CUfunction,
    refresh: CUfunction,
    buffers: &ModelBuffers,
    layout: &Layout,
    inputs: &ActorInputs,
) -> Result<()> {
    let weights = upload(driver, &inputs.weights)?;
    let perturbation = upload(driver, &inputs.perturbations)?;
    let arguments = buffers.refresh_arguments(layout);
    let actor_arguments = [
        Address(weights),
        Address(offset(buffers.y, layout.observation)),
        Address(perturbation),
        Address(offset(buffers.p, layout.action)),
        Unsigned(WORLDS),
        Unsigned(ACTIONS as u32),
        Unsigned(1),
        Unsigned(layout.y_stride),
        Unsigned(layout.p_stride),
    ];
    let stages = [
        batched(refresh, &arguments, WORLDS, &[]),
        batched(actor, &actor_arguments, WORLDS * ACTIONS as u32, &[0]),
        batched(refresh, &arguments, WORLDS, &[1]),
    ];
    // The first refresh publishes observations, the actor writes the model's input slots,
    // and the second refresh consumes those slots on the same stream.
    let graph = unsafe { driver.build_kernel_graph(&stages) }?;
    let mut timer = driver.graph_timer()?;
    let stream = CUstream::null();
    for _ in 0..8 {
        unsafe { timer.measure(&graph, stream) }?;
    }
    let mut times = (0..31)
        .map(|_| unsafe { timer.measure(&graph, stream) })
        .collect::<std::result::Result<Vec<_>, _>>()?;
    times.sort_unstable();
    let elapsed = times[times.len() / 2].as_secs_f64() * 1e6;
    compare_signals(driver, refresh, buffers, layout, inputs)?;
    println!(
        "{WORLDS} worlds: Modelica observation, resident actor, Modelica actuator refresh, median {elapsed:.1} us"
    );
    drop(graph);
    driver.free(weights)?;
    driver.free(perturbation)?;
    Ok(())
}

fn offset(base: CUdeviceptr, elements: u32) -> CUdeviceptr {
    base + u64::from(elements) * size_of::<f64>() as u64
}

fn compare_signals(
    driver: &CudaDriver,
    refresh: CUfunction,
    buffers: &ModelBuffers,
    layout: &Layout,
    inputs: &ActorInputs,
) -> Result<()> {
    let worlds = WORLDS as usize;
    let mut y = vec![0.0; worlds * layout.y_stride as usize];
    let mut p = vec![0.0f64; worlds * layout.p_stride as usize];
    let mut status = vec![0u8; worlds * size_of::<i32>()];
    driver.copy_d2h(&mut y, buffers.y)?;
    driver.copy_d2h(&mut p, buffers.p)?;
    driver.copy_bytes_d2h(&mut status, buffers.status)?;
    if status.iter().any(|&byte| byte != 0) {
        return Err("AgiBot policy signals reported a failed refresh".into());
    }

    let means = inputs.means_for(&y, layout.y_stride as usize, layout.observation as usize);
    let action = layout.action as usize;
    for (arena, expected) in p
        .chunks_exact_mut(layout.p_stride as usize)
        .zip(means.chunks_exact(ACTIONS))
    {
        let lane = &mut arena[action..action + ACTIONS];
        for (&actual, &expected) in lane.iter().zip(expected) {
            if actual.to_bits() != expected.to_bits() {
                return Err(format!(
                    "resident action {actual} differed from ordered policy action {expected}"
                )
                .into());
            }
        }
        lane.copy_from_slice(expected);
    }
    let arguments = buffers.refresh_arguments(layout);
    driver.copy_h2d(buffers.p, &p)?;
    let standalone = batched(refresh, &arguments, WORLDS, &[]);
    // Replay the same Modelica actuator refresh with the verified host action as a control.
    let graph = unsafe { driver.build_kernel_graph(&[standalone]) }?;
    unsafe { graph.enqueue(CUstream::null()) }?;
    let mut reference = vec![0.0; y.len()];
    driver.copy_d2h(&mut reference, buffers.y)?;
    compare_effort(&y, &reference, layout)?;
    Ok(())
}

fn compare_effort(observed: &[f64], reference: &[f64], layout: &Layout) -> Result<()> {
    let stride = layout.y_stride as usize;
    let start = layout.effort as usize;
    let efforts = |values: &[f64]| -> Vec<u64> {
        values
            .chunks_exact(stride)
            .flat_map(|row| {
                row[start..start + ACTIONS]
                    .iter()
                    .map(|value| value.to_bits())
            })
            .collect()
    };
    let observed = efforts(observed);
    if !observed
        .iter()
        .any(|&bits| f64::from_bits(bits).abs() > 0.0)
        || observed != efforts(reference)
    {
        return Err(
            "resident actuator efforts did not match the nonzero host-action control".into(),
        );
    }
    println!(
        "{} actions and motor efforts matched bitwise",
        WORLDS as usize * ACTIONS
    );
    Ok(())
}

pub(super) fn replay(
    driver: &CudaDriver,
    actor: CUfunction,
    model: &Path,
    offsets: &[u32],
) -> Result<()> {
    let layout = Layout::parse(offsets)?;
    let module = driver.load_cubin(model)?;
    let refresh = entry(driver, module, "refresh_batch")?;
    let buffers = ModelBuffers::allocate(driver, &layout)?;
    buffers.initialize(driver, module, &layout)?;
    resident_replay(
        driver,
        actor,
        refresh,
        &buffers,
        &layout,
        &ActorInputs::fixture(),
    )?;
    for address in [buffers.y, buffers.p, buffers.status, buffers.workspace] {
        driver.free(address)?;
    }
    Ok(())
}
