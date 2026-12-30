// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Time the same state and loss gradient on each device schedule.
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaKernelArgument as Arg,
    CudaKernelStage,
};
use std::{env, error::Error, path::Path};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
const WARMUP: usize = 10;
const SAMPLES: usize = 48;
const LAUNCHES: usize = 16;
const SEED: [f64; 4] = [1.0, 0.01, 0.2, -0.1];

#[derive(Clone, Copy)]
struct Case {
    label: &'static str,
    contacts: usize,
    grouped: bool,
}

impl Case {
    fn points(self, n: usize) -> Vec<f64> {
        let active = n * self.contacts / 16;
        let mut pairs = Vec::with_capacity(n * 2);
        for lane in 0..n {
            let index = if self.grouped {
                lane
            } else {
                (lane % 16) * (n / 16) + lane / 16
            };
            let i = index + 1;
            let base = if index < active { 0.003 } else { 0.030 };
            let gap = base + 0.001 * ((i % 101) as f64 + 0.5) / 101.0;
            let speed = -0.95 - 0.001 * ((37 * i) % 101) as f64;
            pairs.extend([gap, speed]);
        }
        pairs
    }
}

const CASES: [Case; 6] = [
    Case {
        label: "flight",
        contacts: 0,
        grouped: true,
    },
    Case {
        label: "one_in_16_sorted",
        contacts: 1,
        grouped: true,
    },
    Case {
        label: "one_in_16_mixed",
        contacts: 1,
        grouped: false,
    },
    Case {
        label: "half_sorted",
        contacts: 8,
        grouped: true,
    },
    Case {
        label: "half_mixed",
        contacts: 8,
        grouped: false,
    },
    Case {
        label: "contact",
        contacts: 16,
        grouped: true,
    },
];

struct Buffers {
    points: CUdeviceptr,
    seed: CUdeviceptr,
    results: CUdeviceptr,
    flags: CUdeviceptr,
    queue: CUdeviceptr,
    n: usize,
}

impl Buffers {
    fn new(driver: &CudaDriver, n: usize) -> Result<Self> {
        Ok(Self {
            points: driver.alloc::<f64>(n * 2)?,
            seed: driver.alloc::<f64>(4)?,
            results: driver.alloc::<f64>(n * 6)?,
            flags: driver.alloc_bytes(n * 4)?,
            queue: driver.alloc_bytes((n + 1) * 4)?,
            n,
        })
    }

    #[allow(unsafe_code)]
    fn graph<'a>(
        &self,
        driver: &'a CudaDriver,
        module: CUmodule,
        layout: &[(&str, u32)],
    ) -> Result<CudaGraph<'a>> {
        let n = u32::try_from(self.n)?;
        let args = [
            Arg::Address(self.points),
            Arg::Address(self.seed),
            Arg::Address(self.results),
            Arg::Address(self.flags),
            Arg::Unsigned(n),
            Arg::Address(self.queue),
        ];
        let ids: Vec<_> = (0..LAUNCHES * layout.len()).collect();
        let mut steps = Vec::new();
        for &(name, block) in layout {
            let function = driver.get_function(module, name)?;
            let grid = if name == "timing_CLEAR" {
                1
            } else {
                n.div_ceil(block)
            };
            steps.push((function, grid, block));
        }
        let stages: Vec<_> = ids
            .iter()
            .map(|&i| {
                let (function, grid, block) = steps[i % steps.len()];
                CudaKernelStage {
                    function,
                    grid: [grid, 1, 1],
                    block: [block, 1, 1],
                    shared_bytes: 0,
                    arguments: &args,
                    predecessors: &ids[i.saturating_sub(1)..i],
                }
            })
            .collect();
        // SAFETY: All entries have the same six ports. Dependencies serialize
        // writes, the single-thread clear precedes each partition, and the
        // queue holds one count plus at most one slot per input.
        Ok(unsafe { driver.build_kernel_graph(&stages)? })
    }

    fn validate_queue(&self, driver: &CudaDriver, points: &[f64]) -> Result<()> {
        let mut queue = vec![0u8; 4 * (self.n + 1)];
        driver.copy_bytes_d2h(&mut queue, self.queue)?;
        let mut words = queue
            .as_chunks::<4>()
            .0
            .iter()
            .map(|word| u32::from_le_bytes(*word) as usize);
        let count = words.next().unwrap();
        let mut ids: Vec<usize> = words.take(count).collect();
        ids.sort_unstable();
        let expected: Vec<_> = points
            .as_chunks::<2>()
            .0
            .iter()
            .enumerate()
            .filter_map(|(i, [x, v])| (*x + 0.020 * v <= 0.0).then_some(i))
            .collect();
        if count != expected.len() || ids != expected {
            return Err("candidate queue must contain every possible contact exactly once".into());
        }
        Ok(())
    }

    fn read(&self, driver: &CudaDriver) -> Result<Vec<f64>> {
        let mut flags = vec![255u8; 4 * self.n];
        driver.copy_bytes_d2h(&mut flags, self.flags)?;
        if let Some(i) = flags.iter().position(|&b| b != 0) {
            return Err(format!("contact timing assertion failed in lane {}", i / 4).into());
        }
        let mut result = vec![f64::NAN; 6 * self.n];
        driver.copy_d2h(&mut result, self.results)?;
        if !result.iter().all(|v| v.is_finite()) {
            return Err("non-finite state or gradient".into());
        }
        Ok(result)
    }

    fn free(self, driver: &CudaDriver) -> Result<()> {
        for p in [self.points, self.seed, self.results, self.flags, self.queue] {
            driver.free(p)?;
        }
        Ok(())
    }
}

#[allow(unsafe_code)]
fn measure(
    driver: &CudaDriver,
    buffers: &Buffers,
    graphs: &[CudaGraph<'_>],
) -> Result<Vec<(u128, Vec<f64>)>> {
    let mut timer = driver.graph_timer()?;
    let mut times = vec![[0u128; SAMPLES]; graphs.len()];
    let mut outputs = vec![Vec::new(); graphs.len()];
    for round in 0..WARMUP + SAMPLES {
        for i in 0..graphs.len() {
            let k = (round + i) % graphs.len();
            // SAFETY: Each graph is launched on the current context, holds
            // the same live buffers and completes before the next launch.
            let dt = unsafe { timer.measure(&graphs[k], CUstream::null())? };
            if round >= WARMUP {
                times[k][round - WARMUP] = dt.as_nanos();
            }
            if round == 0 {
                outputs[k] = buffers.read(driver)?;
            }
        }
    }
    Ok(times
        .into_iter()
        .zip(outputs)
        .map(|(mut t, y)| {
            t.sort_unstable();
            (
                (t[SAMPLES / 2 - 1] + t[SAMPLES / 2]) / (2 * LAUNCHES) as u128,
                y,
            )
        })
        .collect())
}

// Closed form for the independent error check only. No integration or
// timing uses the expected solution.
fn analytic(x: &[f64; 2], seed: [f64; 4]) -> [f64; 6] {
    let [gap, speed] = *x;
    let (h, k, b) = (0.020, 90000.0, 120.0);
    if gap + h * speed > 0.0 {
        return [gap + h * speed, speed, h, h, seed[0], h * seed[0] + seed[1]];
    }
    let omega = f64::sqrt(k - b * b * 0.25);
    let duration = (b * omega).atan2(0.5 * b * b - k) / omega;
    let e = (-0.5 * b * duration).exp();
    let on = -gap / speed;
    let drift = h - duration - b / k;
    let times = seed[2] + seed[3];
    [
        -e * (gap + speed * drift),
        -e * speed,
        on,
        on + duration,
        -e * seed[0] - times / speed,
        -e * (seed[0] * drift + seed[1]) + times * gap / (speed * speed),
    ]
}

fn errors(points: &[f64], output: &[f64], seed: [f64; 4]) -> [f64; 6] {
    let mut peaks = [0.0_f64; 6];
    for (x, y) in points
        .as_chunks::<2>()
        .0
        .iter()
        .zip(output.as_chunks::<6>().0)
    {
        let actual = analytic(x, seed);
        for i in 0..6 {
            peaks[i] = peaks[i].max((actual[i] - y[i]).abs());
        }
    }
    peaks
}

#[derive(Clone, Copy)]
enum Method {
    Direct(u32),
    Compact(u32),
    Grid(usize, u32),
}

impl Method {
    fn label(self) -> String {
        match self {
            Self::Direct(n) => format!("event-{n}"),
            Self::Compact(n) => format!("compact-{n}"),
            Self::Grid(n, t) => format!("grid-{n}-{t}"),
        }
    }
}

#[allow(unsafe_code)]
fn evaluate(
    driver: &CudaDriver,
    buffers: &Buffers,
    graph: &CudaGraph<'_>,
    points: &[f64],
    seed: [f64; 4],
) -> Result<Vec<f64>> {
    driver.copy_h2d(buffers.points, points)?;
    driver.copy_h2d(buffers.seed, &seed)?;
    driver.copy_h2d(buffers.results, &vec![f64::NAN; 6 * buffers.n])?;
    driver.copy_bytes_h2d(buffers.flags, &vec![255; 4 * buffers.n])?;
    // SAFETY: Same lifetime and serialized access as in measure.
    unsafe {
        driver.graph_timer()?.measure(graph, CUstream::null())?;
    }
    buffers.read(driver)
}

fn check_gradient(
    driver: &CudaDriver,
    buffers: &Buffers,
    graph: &CudaGraph<'_>,
    points: &[f64],
    speed: &[f64],
) -> Result<()> {
    let seed = [0., 1., 0., 0.];
    let eps = 1e-9;
    let perturb = |dx| {
        let mut work = points.to_owned();
        for x in work.iter_mut().step_by(2) {
            *x += dx;
        }
        evaluate(driver, buffers, graph, &work, seed)
    };
    let plus = perturb(eps)?;
    let minus = perturb(-eps)?;
    for ((row, high), low) in speed
        .as_chunks::<6>()
        .0
        .iter()
        .zip(plus.as_chunks::<6>().0)
        .zip(minus.as_chunks::<6>().0)
    {
        if high[2..4] != row[2..4] || low[2..4] != row[2..4] {
            return Err("perturbation crosses a change of discrete tape".into());
        }
        let fd = (high[1] - low[1]) / (2. * eps);
        if (fd - row[4]).abs() > 1e-4 {
            return Err(format!(
                "sampled speed pullback {} disagrees with centered difference {fd}",
                row[4]
            )
            .into());
        }
    }
    Ok(())
}

fn bit_match(a: &[f64], b: &[f64]) -> bool {
    a.len() == b.len() && a.iter().zip(b).all(|(l, r)| l.to_bits() == r.to_bits())
}

fn validate(
    driver: &CudaDriver,
    buffers: &Buffers,
    methods: &[Method],
    graphs: &[CudaGraph<'_>],
    points: &[f64],
) -> Result<Vec<f64>> {
    let seed = [0.0, 1.0, 0.0, 0.0];
    let mut error = Vec::new();
    let mut reference = Vec::new();
    for (&method, g) in methods.iter().zip(graphs) {
        let speed = evaluate(driver, buffers, g, points, seed)?;
        let peak = errors(points, &speed, seed);
        if !matches!(method, Method::Grid(..)) && peak.iter().any(|&p| p > 1e-9) {
            return Err(format!("incorrect contact state or speed derivative {peak:?}").into());
        }
        error.push(peak[4]);
        match method {
            Method::Direct(_) => reference = speed,
            Method::Compact(_) => {
                buffers.validate_queue(driver, points)?;
                if !bit_match(&reference, &speed) {
                    return Err("compaction changed a speed pullback".into());
                }
            }
            Method::Grid(..) => check_gradient(driver, buffers, g, points, &speed)?,
        }
    }
    Ok(error)
}

type Schedules<'a> = (Vec<Method>, Vec<CudaGraph<'a>>);

fn schedules<'a>(
    driver: &'a CudaDriver,
    buffers: &Buffers,
    modules: &[(usize, CUmodule)],
) -> Result<Schedules<'a>> {
    let m = modules[0].1;
    let mut methods = Vec::new();
    let mut graphs = Vec::new();
    for threads in [32, 128] {
        methods.push(Method::Direct(threads));
        graphs.push(buffers.graph(driver, m, &[("timing_EVENT", threads)])?);
        methods.push(Method::Compact(threads));
        graphs.push(buffers.graph(
            driver,
            m,
            &[
                ("timing_CLEAR", 1),
                ("timing_PARTITION", 128),
                ("timing_RESOLVE", threads),
            ],
        )?);
        for &(ticks, m) in modules {
            methods.push(Method::Grid(ticks, threads));
            graphs.push(buffers.graph(driver, m, &[("timing_GRID", threads)])?);
        }
    }
    Ok((methods, graphs))
}

fn state_pass(peak: &[f64; 6]) -> bool {
    peak[0] <= 1e-4 && peak[1] <= 0.01 && peak[2] <= 1e-4 && peak[3] <= 1e-4
}

fn held_out() -> Vec<f64> {
    // Same independent phase sweep and near-boundary challenge as ContactTiming.
    let mut points = Vec::with_capacity(2 * 769);
    for i in 0..768 {
        let gap = 0.003 + 0.001 * ((i % 256) as f64 + 0.5) / 256.0;
        let speed = -0.95 - 0.05 * (i / 256) as f64;
        points.extend([gap, speed]);
    }
    points.extend([0.00348214, -1.0]);
    points
}

fn validation_gate(driver: &CudaDriver, modules: &[(usize, CUmodule)]) -> Result<Vec<bool>> {
    let points = held_out();
    let buffers = Buffers::new(driver, points.len() / 2)?;
    let (methods, graphs) = schedules(driver, &buffers, modules)?;
    let speed_error = validate(driver, &buffers, &methods, &graphs, &points)?;
    let mut pass = Vec::new();
    let mut direct = Vec::new();
    for (i, (&method, g)) in methods.iter().zip(&graphs).enumerate() {
        let values = evaluate(driver, &buffers, g, &points, SEED)?;
        let peak = errors(&points, &values, SEED);
        if i == 0 {
            direct = values.clone();
        }
        if !matches!(method, Method::Grid(..))
            && (!bit_match(&direct, &values) || peak.iter().any(|&p| p > 1e-9))
        {
            return Err(format!("held-out event accuracy failed {peak:?}").into());
        }
        pass.push(state_pass(&peak));
        eprintln!(
            "held-out {} state/time {} worst gap {:.6e} speed {:.6e} on {:.6e} off {:.6e} dv/dgap {:.6e}",
            method.label(),
            pass[i],
            peak[0],
            peak[1],
            peak[2],
            peak[3],
            speed_error[i]
        );
    }
    drop(graphs);
    buffers.free(driver)?;
    Ok(pass)
}

fn run_width(
    driver: &CudaDriver,
    modules: &[(usize, CUmodule)],
    n: usize,
    held: &[bool],
) -> Result<()> {
    let buffers = Buffers::new(driver, n)?;
    let (methods, graphs) = schedules(driver, &buffers, modules)?;
    for case in CASES {
        if n == 1 && !matches!(case.contacts, 0 | 16) {
            continue;
        }
        let points = case.points(n);
        let speed_error = validate(driver, &buffers, &methods, &graphs, &points)?;
        driver.copy_h2d(buffers.points, &points)?;
        driver.copy_h2d(buffers.seed, &SEED)?;
        let batch = measure(driver, &buffers, &graphs)?;
        for (i, (ns, y)) in batch.iter().enumerate() {
            let peak = errors(&points, y, SEED);
            let state_ok = state_pass(&peak) && (case.contacts == 0 || held[i]);
            let method = methods[i];
            if (!matches!(method, Method::Grid(..)) || case.contacts == 0)
                && peak.iter().any(|&p| p > 1e-9)
            {
                return Err(format!("incorrect contact trajectory {peak:?}").into());
            }
            if !matches!(method, Method::Grid(..)) && !bit_match(&batch[0].1, y) {
                return Err("compaction changed a state or gradient".into());
            }
            let label = method.label();
            println!(
                "{n}\t{}\t{label}\t{ns}\t{:.4}\t{state_ok}\t{:.6e}\t{:.6e}\t{:.6e}\t{:.6e}\t{:.6e}\t{:.6e}",
                case.label,
                *ns as f64 / batch[0].0 as f64,
                peak[0],
                peak[1],
                peak[2],
                peak[3],
                speed_error[i],
                peak[4].max(peak[5])
            );
        }
    }
    drop(graphs);
    buffers.free(driver)
}

fn run(driver: &CudaDriver) -> Result<()> {
    let mut args = env::args_os().skip(1);
    let mut modules = Vec::new();
    while let Some(raw) = args.next() {
        let steps: usize = raw.to_str().ok_or("invalid tick count")?.parse()?;
        if steps == 0 || modules.iter().any(|&(k, _)| k == steps) {
            return Err("expected unique positive tick counts".into());
        }
        let cubin = args.next().ok_or("missing module for tick count")?;
        modules.push((steps, driver.load_cubin(Path::new(&cubin))?));
    }
    if modules.is_empty() {
        return Err("expected tick counts paired with CUDA module paths".into());
    }
    println!(
        "worlds\tlayout\tmethod\tmedian_ns\ttime_over_event_32\tstate_ok\tgap_m\tspeed_m_per_s\ton_s\toff_s\tdv_dgap_error\tgradient_error"
    );
    let held = validation_gate(driver, &modules)?;
    for n in [1, 2048, 4096, 65536] {
        run_width(driver, &modules, n, &held)?;
    }
    Ok(())
}

fn main() -> Result<()> {
    let driver = CudaDriver::new()?;
    driver.in_context(|| run(&driver))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn held_out_contains_phase_sweep_and_release_challenge() {
        let points = held_out();
        let (states, tail) = points.as_chunks::<2>();
        assert!(tail.is_empty());
        assert_eq!(states.len(), 769);
        assert_eq!(states.last(), Some(&[0.00348214, -1.0]));
        for xy in states {
            let y = analytic(xy, SEED);
            assert!(y[2] > 0.0 && y[2] < y[3] && y[3] < 0.020);
            assert!(y.iter().all(|x| x.is_finite()));
        }
        let release = analytic(states.last().unwrap(), SEED)[3];
        assert!(!state_pass(&[0., 0., 0., 0.0129 - release, 0., 0.]));
        assert!(state_pass(&[0., 0., 0., 1e-4, 0., 0.]));
    }

    #[test]
    fn sorting_changes_only_lane_assignment() {
        for [a, b] in [[CASES[1], CASES[2]], [CASES[3], CASES[4]]] {
            let key = |x: Case| {
                let points = x.points(2048);
                let mut bits: Vec<_> = points
                    .as_chunks::<2>()
                    .0
                    .iter()
                    .map(|v| v.map(f64::to_bits))
                    .collect();
                bits.sort_unstable();
                bits
            };
            assert_eq!(key(a), key(b));
            assert_ne!(a.points(2048), b.points(2048));
        }
    }

    #[test]
    fn two_event_times_and_final_speed_match_known_solution() {
        let truth = analytic(&[0.004, -1.0], [0., 1., 0., 0.]);
        assert!((truth[2] - 0.004).abs() < 1e-14);
        assert!((truth[3] - 0.013317848).abs() < 1e-9);
        assert_eq!(truth[4], 0.);
        assert!((truth[1] + truth[5]).abs() < 1e-14);
    }
}
