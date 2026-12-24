//! Compare generated CUDA stages with the ordinary generated Rust function.

use rumoca_exec_cuda::{
    CUdeviceptr, CUstream, CudaDriver, CudaGraph, CudaMap, CudaMapBuffers, CudaMapEntry,
    CudaMapGraphStage,
};
use serde_json::Value;
use std::{
    error::Error,
    fs,
    io::{self, Write},
    mem::size_of,
    path::Path,
    process::{Command, Stdio},
};

const WORLDS: u32 = 257;
const INPUT_CELLS: usize = 128;
const OUTPUT_CELLS: usize = 64;

fn reference(executable: &Path, input: &[f64]) -> Result<Vec<u8>, Box<dyn Error>> {
    let mut child = Command::new(executable)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()?;
    let mut stdin = child.stdin.take().ok_or("reference stdin unavailable")?;
    for cell in input {
        stdin.write_all(&cell.to_le_bytes())?;
    }
    drop(stdin);
    let output = child.wait_with_output()?;
    if !output.status.success() {
        return Err("generated Rust reference failed".into());
    }
    Ok(output.stdout)
}

fn number(value: &Value) -> Result<u32, Box<dyn Error>> {
    Ok(u32::try_from(
        value
            .as_u64()
            .ok_or("expected an unsigned dispatch count")?,
    )?)
}

#[derive(Clone, Copy)]
struct DeviceValues {
    ptr: CUdeviceptr,
    width: usize,
}

fn binary64_width(ty: &Value) -> Result<usize, Box<dyn Error>> {
    if ty["scalar"]["profile"]["format"] != "binary64" {
        return Err("the replay expects binary64 cells".into());
    }
    Ok(number(&ty["scalar_count"])? as usize)
}

fn stage_inputs(
    map: &Value,
    invocation: &Value,
    arguments: &[DeviceValues],
    results: &[DeviceValues],
) -> Result<Vec<u8>, Box<dyn Error>> {
    let bindings = invocation["inputs"].as_array().ok_or("missing arguments")?;
    let operands = bindings
        .iter()
        .map(|binding| {
            let operand = if let Some(argument) = binding.get("argument") {
                arguments.get(number(argument)? as usize)
            } else {
                results.get(number(&binding["stage"])? as usize)
            };
            operand.copied().ok_or_else(|| "missing operand".into())
        })
        .collect::<Result<Vec<_>, Box<dyn Error>>>()?;
    let captures = map["stage"]["inputs"]
        .as_array()
        .ok_or("missing captures")?;
    for capture in captures {
        let width = binary64_width(&capture[1])?;
        let operand = operands
            .get(number(&capture[0])? as usize)
            .ok_or("missing captured operand")?;
        if operand.width != width {
            return Err("stage operand has the wrong width".into());
        }
    }
    Ok(operands
        .iter()
        .flat_map(|operand| operand.ptr.to_ne_bytes())
        .collect())
}

#[allow(unsafe_code)]
fn execute(
    plan: &Value,
    cubin: &Path,
    batches: &[Vec<f64>],
) -> Result<Vec<Vec<f64>>, Box<dyn Error>> {
    let maps = plan["maps"].as_array().ok_or("missing map entries")?;
    let compositions = plan["compositions"]
        .as_array()
        .ok_or("missing compositions")?;
    let [composition] = compositions.as_slice() else {
        return Err("expected a single compiler-issued composition".into());
    };
    let stages = composition["stages"]
        .as_array()
        .ok_or("missing stage order")?;
    let driver = CudaDriver::new()?;
    let module = driver.load_cubin(cubin)?;
    let stream = driver.stream_create()?;
    let argument = DeviceValues {
        ptr: driver.alloc::<f64>(INPUT_CELLS * WORLDS as usize)?,
        width: INPUT_CELLS,
    };
    let mut results = Vec::with_capacity(stages.len());
    let mut ready = Vec::with_capacity(stages.len());
    for invocation in stages {
        let family = &invocation["family"];
        let map = maps
            .iter()
            .find(|map| &map["family"] == family)
            .ok_or("composition references an absent stage")?;
        let stage = &map["stage"];
        let points = number(&stage["points"])? as usize;
        let width = points
            .checked_mul(binary64_width(&stage["result"])?)
            .ok_or("result size overflow")?;
        let cells = width
            .checked_mul(WORLDS as usize)
            .ok_or("batch size overflow")?;
        let symbol = format!("RowPipeline_map_{}_batch", number(family)?);
        // The module and all of its disjoint allocations stay live through stream completion.
        let kernel = unsafe {
            driver.bind_pointwise_map(
                module,
                CudaMapEntry {
                    symbol: &symbol,
                    workers_per_world: number(&map["threads"])?,
                    block_threads: number(&map["block_threads"])?,
                    occupancy_waves: number(&map["occupancy_waves"])?,
                    workspace_bytes_per_thread: number(&map["workspace_bytes"])? as usize,
                },
                WORLDS,
            )?
        };
        let pointers = stage_inputs(map, invocation, &[argument], &results)?;
        let inputs = driver.alloc_bytes(pointers.len())?;
        driver.copy_bytes_h2d(inputs, &pointers)?;
        let output = driver.alloc::<f64>(cells)?;
        let status_bytes = points
            .checked_mul(WORLDS as usize)
            .ok_or("status domain overflow")?
            .checked_mul(size_of::<i32>())
            .ok_or("status size overflow")?;
        let status = driver.alloc_bytes(status_bytes)?;
        let buffers = CudaMapBuffers {
            inputs,
            results: output,
            workspace: driver.alloc_bytes(kernel.workspace_bytes())?,
            status,
        };
        let mut predecessors = invocation["inputs"]
            .as_array()
            .ok_or("missing arguments")?
            .iter()
            .filter_map(|binding| binding.get("stage"))
            .map(|index| number(index).map(|index| index as usize))
            .collect::<Result<Vec<_>, _>>()?;
        predecessors.sort_unstable();
        predecessors.dedup();
        ready.push((kernel, buffers, status_bytes, predecessors));
        results.push(DeviceValues { ptr: output, width });
    }
    let published = composition["results"]
        .as_array()
        .ok_or("missing result bindings")?;
    let [result] = published.as_slice() else {
        return Err("the replay expects one published result".into());
    };
    let result = results
        .get(number(result)? as usize)
        .ok_or("result unavailable")?;
    if result.width != OUTPUT_CELLS || stages.len() != 2 {
        return Err("unexpected final layout or stage count".into());
    }
    let graph_stages: Vec<_> = ready
        .iter()
        .map(|(map, buffers, _, predecessors)| CudaMapGraphStage {
            map,
            buffers,
            predecessors,
        })
        .collect();
    // The manifest provides the producer indices and the setup above keeps
    // all module and buffer allocations live across replays.
    let graph = unsafe { driver.build_pointwise_graph(&graph_stages)? };
    let observations = replay_batches(&driver, stream, &graph, &ready, argument, *result, batches)?;
    drop(graph);
    driver.stream_destroy(stream)?;
    Ok(observations)
}

type BoundStage<'device> = (CudaMap<'device>, CudaMapBuffers, usize, Vec<usize>);

#[allow(unsafe_code)]
fn replay_batches(
    driver: &CudaDriver,
    stream: CUstream,
    graph: &CudaGraph<'_>,
    stages: &[BoundStage<'_>],
    argument: DeviceValues,
    output: DeviceValues,
    batches: &[Vec<f64>],
) -> Result<Vec<Vec<f64>>, Box<dyn Error>> {
    let mut observations = Vec::with_capacity(batches.len());
    for input in batches {
        if input.len() != INPUT_CELLS * WORLDS as usize {
            return Err("unexpected input layout".into());
        }
        driver.copy_h2d(argument.ptr, input)?;
        unsafe { graph.enqueue(stream)? };
        driver.stream_synchronize(stream)?;
        for (_, buffers, bytes, _) in stages {
            let mut observed = vec![0; *bytes];
            driver.copy_bytes_d2h(&mut observed, buffers.status)?;
            if observed.iter().any(|code| *code != 0) {
                return Err("generated CUDA stage reported a fault".into());
            }
        }
        let mut observed = vec![0.; OUTPUT_CELLS * WORLDS as usize];
        driver.copy_d2h(&mut observed, output.ptr)?;
        observations.push(observed);
    }
    Ok(observations)
}

fn main() -> Result<(), Box<dyn Error>> {
    let arguments: Vec<_> = std::env::args_os().collect();
    let [_, dispatch, cubin, cpu] = arguments.as_slice() else {
        return Err("expected DISPATCH CUBIN RUST_REFERENCE".into());
    };
    let input: Vec<_> = (0..INPUT_CELLS * WORLDS as usize)
        .map(|index| (i32::try_from(index % 257).expect("small fixture index") - 123) as f64 * 0.25)
        .collect();
    let second = input.iter().rev().map(|cell| cell + 0.125).collect();
    let batches = [input, second];
    let plan = serde_json::from_slice(&fs::read(dispatch)?)?;
    let observed = execute(&plan, Path::new(cubin), &batches)?;
    for (input, replay) in batches.iter().zip(&observed) {
        let expected = reference(Path::new(cpu), input)?;
        let bits: Vec<_> = replay.iter().flat_map(|cell| cell.to_le_bytes()).collect();
        if bits != expected {
            return Err(io::Error::other("CUDA graph and generated Rust results differ").into());
        }
    }
    println!(
        "2 ordered kernels per CUDA graph replay, {WORLDS} worlds, {} exact results",
        observed.iter().map(Vec::len).sum::<usize>()
    );
    Ok(())
}
