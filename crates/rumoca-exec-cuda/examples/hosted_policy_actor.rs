//! Numerically check and time resident Modelica policy inference.

#![allow(unsafe_code)]

mod hosted_policy_actor {
    pub(super) mod signals;
}

use hosted_policy_actor::signals;
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CUstream, CudaDriver, CudaKernelArgument, CudaKernelStage,
};
use std::{error::Error, path::Path, time::Duration};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

const FEATURES: usize = 32;
const ACTIONS: usize = 29;
const WORLDS: u32 = 8192;
const THREADS: u32 = 128;
const OBSERVATION_STRIDE: usize = FEATURES + 5;
const ACTION_STRIDE: usize = ACTIONS + 7;
const PADDING: f64 = 948273.125;

fn main() -> Result<()> {
    let mut arguments = std::env::args_os().skip(1);
    let path = arguments
        .next()
        .ok_or("expected the generated policy actor cubin")?;
    let device = CudaDriver::new()?;
    let actor = device.get_function(device.load_cubin(Path::new(&path))?, "hosted_policy_actor")?;
    replay(&device, actor)?;
    if let Some(model) = arguments.next() {
        let values = arguments
            .map(|arg| -> Result<u32> { Ok(arg.to_str().ok_or("non-UTF8 model layout")?.parse()?) })
            .collect::<Result<Vec<_>>>()?;
        signals::replay(&device, actor, Path::new(&model), &values)?;
    }
    Ok(())
}

struct ActorInputs {
    weights: Vec<f64>,
    observations: Vec<f64>,
    action_noise: Vec<f64>,
}

impl ActorInputs {
    fn fixture() -> Self {
        let count = WORLDS as usize;
        let mut state = 1234567u32;
        let mut values = |size, scale| {
            (0..size)
                .map(|_| {
                    state = state.wrapping_mul(1664525).wrapping_add(1013904223);
                    (f64::from(state) / 2147483648.0 - 1.0) * scale
                })
                .collect()
        };
        Self {
            weights: values(FEATURES * ACTIONS, 0.137),
            observations: values(OBSERVATION_STRIDE * count, 3.125),
            action_noise: values(ACTIONS * count, 0.217),
        }
    }

    fn means(&self) -> Vec<f64> {
        self.means_for(&self.observations, OBSERVATION_STRIDE, 0)
    }

    fn means_for(&self, observations: &[f64], stride: usize, observation: usize) -> Vec<f64> {
        observations
            .chunks_exact(stride)
            .map(|row| &row[observation..observation + FEATURES])
            .flat_map(|observation| {
                self.weights
                    .as_chunks::<FEATURES>()
                    .0
                    .iter()
                    .map(move |weights| {
                        weights
                            .iter()
                            .zip(observation)
                            .map(|(w, x)| w * x)
                            .sum::<f64>()
                    })
            })
            .zip(&self.action_noise)
            .map(|(mean, noise)| mean + noise)
            .collect()
    }
}

fn upload(driver: &CudaDriver, values: &[f64]) -> Result<CUdeviceptr> {
    let address = driver.alloc::<f64>(values.len())?;
    driver.copy_h2d(address, values)?;
    Ok(address)
}

fn replay(driver: &CudaDriver, function: CUfunction) -> Result<()> {
    let inputs = ActorInputs::fixture();
    let means = inputs.means();
    let addresses = [
        upload(driver, &inputs.weights)?,
        upload(driver, &inputs.observations)?,
        upload(driver, &inputs.action_noise)?,
        upload(driver, &vec![PADDING; WORLDS as usize * ACTION_STRIDE])?,
    ];
    for linear in [true, false] {
        let (result, elapsed) = measure(driver, function, addresses, linear)?;
        let (exact, max_ulp) = compare(&means, &result, linear)?;
        println!(
            "{WORLDS} worlds, {ACTIONS} actions, linear={linear}: {exact}/{} bitwise, max {max_ulp} ULP, median {:.1} us",
            means.len(),
            elapsed.as_secs_f64() * 1e6,
        );
    }
    for address in addresses {
        driver.free(address)?;
    }
    Ok(())
}

fn measure(
    driver: &CudaDriver,
    function: CUfunction,
    addresses: [CUdeviceptr; 4],
    linear: bool,
) -> Result<(Vec<f64>, Duration)> {
    use CudaKernelArgument::{Address, Unsigned};
    let [weights, observations, action_noise, actions] = addresses;
    let arguments = [
        Address(weights),
        Address(observations),
        Address(action_noise),
        Address(actions),
        Unsigned(WORLDS),
        Unsigned(ACTIONS as u32),
        Unsigned(u32::from(linear)),
        Unsigned(OBSERVATION_STRIDE as u32),
        Unsigned(ACTION_STRIDE as u32),
    ];
    let stage = CudaKernelStage {
        function,
        grid: [(WORLDS * ACTIONS as u32).div_ceil(THREADS), 1, 1],
        block: [THREADS, 1, 1],
        shared_bytes: 0,
        arguments: &arguments,
        predecessors: &[],
    };
    // All allocations and the module outlive the graph. The timer waits on the same stream.
    let graph = unsafe { driver.build_kernel_graph(&[stage]) }?;
    let stream = CUstream::null();
    let mut timer = driver.graph_timer()?;
    for _ in 0..8 {
        unsafe { timer.measure(&graph, stream) }?;
    }
    let mut timings = (0..31)
        .map(|_| unsafe { timer.measure(&graph, stream) })
        .collect::<std::result::Result<Vec<_>, _>>()?;
    timings.sort_unstable();
    let mut observed = vec![0.0; WORLDS as usize * ACTION_STRIDE];
    driver.copy_d2h(&mut observed, actions)?;
    Ok((observed, timings[timings.len() / 2]))
}

fn compare(means: &[f64], result: &[f64], linear: bool) -> Result<(usize, u64)> {
    let mut exact = 0;
    let mut max_ulp = 0;
    if !result
        .as_chunks::<ACTION_STRIDE>()
        .0
        .iter()
        .all(|row| row[ACTIONS..].iter().all(|&value| value == PADDING))
    {
        return Err("device policy wrote outside active action cells".into());
    }
    let values = result
        .as_chunks::<ACTION_STRIDE>()
        .0
        .iter()
        .flat_map(|row| &row[..ACTIONS]);
    for (index, (&mean, &actual)) in means.iter().zip(values).enumerate() {
        let expected = if linear { mean } else { mean.tanh() };
        let ulp = expected.to_bits().abs_diff(actual.to_bits());
        if !actual.is_finite() || ulp > if linear { 0 } else { 4 } {
            return Err(
                format!("action {index}: expected {expected}, got {actual} ({ulp} ULP)").into(),
            );
        }
        exact += usize::from(ulp == 0);
        max_ulp = max_ulp.max(ulp);
    }
    Ok((exact, max_ulp))
}
