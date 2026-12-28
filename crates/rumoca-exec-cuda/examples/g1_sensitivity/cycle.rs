// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Assemble the 50 Hz policy boundary and the four implicit physics ticks
//! in one CUDA graph. The model owns the arithmetic in both directions.
use super::{
    Batch, DIFF, INPUT, NU, NV, OBSERVATION, OUTPUT, Result, Rule, STATE, objective::compare,
    replay::read,
};
use crate::g1_plant::{Interval, Launch, Observation, Pool, checkpoint::Checkpoint};
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUmodule, CUstream, CudaDriver, CudaGraph};
use std::{ffi::OsString, path::Path};

const RECORD: usize = STATE + NU * 2 + 2;
const CONTEXT: usize = 72;
const EVENTS: usize = 97;
const VALUES: usize = 360;
const DIRECT: usize = NU * 2 + 2;
pub(super) const PHASES: usize = 3;

#[derive(Clone, Copy)]
pub(super) struct Ports {
    pub(super) module: CUmodule,
    pub(super) n: u32,
    pub(super) record: Ptr,
    pub(super) warm: Ptr,
    pub(super) context: Ptr,
    pub(super) events: Ptr,
    pub(super) cotangent: Ptr,
    pub(super) values: Ptr,
    pub(super) direct: Ptr,
    pub(super) gradient: Ptr,
    pub(super) status: Ptr,
    pub(super) saved: Option<Checkpoint>,
}

fn check_layout(driver: &CudaDriver, module: CUmodule) -> Result<()> {
    const WORDS: [usize; 12] = [
        1,
        INPUT,
        OUTPUT,
        OBSERVATION,
        STATE,
        DIFF,
        RECORD,
        CONTEXT,
        EVENTS,
        VALUES,
        DIRECT,
        PHASES,
    ];
    verify_layout(driver, module, "rmc_cycle_layout", &WORDS)
}

pub(super) fn verify_layout(
    driver: &CudaDriver,
    module: CUmodule,
    name: &str,
    expected: &[usize],
) -> Result<()> {
    let (&version, shape) = expected.split_first().ok_or("missing layout version")?;
    if layout_version(driver, module, name, shape)? != version {
        return Err("incompatible policy and physics layout version".into());
    }
    Ok(())
}

pub(super) fn layout_version(
    driver: &CudaDriver,
    module: CUmodule,
    name: &str,
    shape: &[usize],
) -> Result<usize> {
    let (address, len) = driver.module_global(module, name)?;
    let mut header = vec![0; 4 * (1 + shape.len())];
    if len != header.len() {
        return Err("wrong length of policy layout".into());
    }
    driver.copy_bytes_d2h(&mut header, address)?;
    let (&version, sizes) = header
        .as_chunks::<4>()
        .0
        .split_first()
        .ok_or("empty layout")?;
    if sizes
        .iter()
        .zip(shape)
        .any(|(&word, &w)| u32::from_le_bytes(word) as usize != w)
    {
        return Err("incompatible policy and physics layout".into());
    }
    Ok(u32::from_le_bytes(version) as usize)
}

impl Ports {
    pub(super) fn new(pool: &mut Pool<'_>, module: CUmodule) -> Result<Self> {
        check_layout(pool.driver(), module)?;
        Ok(Self {
            module,
            n: u32::try_from(pool.worlds())?,
            record: pool.rows(4 * RECORD)?,
            warm: pool.rows(4 * NV)?,
            context: pool.rows(4 * CONTEXT)?,
            events: pool.rows(4 * EVENTS)?,
            cotangent: pool.rows(4 * VALUES)?,
            values: pool.rows(4 * VALUES)?,
            direct: pool.rows(4 * DIRECT)?,
            gradient: pool.rows(4 * RECORD)?,
            status: pool.rows(4 * PHASES)?,
            saved: None,
        })
    }

    /// By default each interval retains only primal inputs. The two passes reuse scratch
    /// buffers and intermediate values in strict time order on a single stream.
    pub(super) fn checkpoint(self, pool: &mut Pool<'_>) -> Result<Self> {
        Ok(Self {
            record: pool.rows(4 * RECORD)?,
            warm: pool.rows(4 * NV)?,
            context: pool.rows(4 * CONTEXT)?,
            events: pool.rows(4 * EVENTS)?,
            ..self
        })
    }

    pub(super) fn worlds(&self) -> usize {
        self.n as usize
    }

    /// The supplied action is the second NU-vector after the state.
    /// It is contiguous only for a single row of this interleaved record.
    pub(super) fn action_slot(&self) -> Result<Ptr> {
        if self.n != 1 {
            return Err("replaying a batched action requires a strided write".into());
        }
        Ok(self.record + ((STATE + NU) * size_of::<f32>()) as Ptr)
    }

    pub(super) fn motor(&self, sample: Ptr) -> Launch {
        Launch::task(
            self.module,
            "rmc_motor",
            &[self.record, self.warm, self.context, sample, self.status],
            self.n,
        )
    }

    pub(super) fn finish(
        &self,
        step: Ptr,
        o: &Observation,
        seed: Ptr,
        status: Ptr,
        reverse: bool,
    ) -> Launch {
        Launch::task(
            self.module,
            "rmc_finish",
            &[
                self.record,
                self.context,
                self.events,
                step,
                o.value,
                self.cotangent,
                self.values,
                if reverse { o.cotangent } else { 0 },
                seed,
                self.direct,
                status,
                self.status,
            ],
            self.n,
        )
    }

    pub(super) fn motor_reverse(&self, gradient: Ptr, status: Ptr) -> Launch {
        Launch::task(
            self.module,
            "rmc_motor_reverse",
            &[
                self.record,
                self.context,
                gradient,
                self.direct,
                self.gradient,
                status,
                self.status,
            ],
            self.n,
        )
    }

    fn prepare(&self, driver: &CudaDriver, source: &Path, dir: &Path) -> Result<()> {
        let n = self.worlds();
        driver.copy_h2d(self.warm, &read(source, "w", n * NV)?)?;
        for (buffer, key, len) in [
            (self.record, "cycle_input", RECORD),
            (self.context, "cycle_context", CONTEXT),
            (self.events, "events", EVENTS),
            (self.cotangent, "cot_cycle", VALUES),
        ] {
            driver.copy_h2d(buffer, &read(dir, key, n * len)?)?;
        }
        Ok(())
    }

    fn verify_status(&self, driver: &CudaDriver, physics: Ptr) -> Result<()> {
        // A failed physics phase skips the next task launch, leaving its
        // sentinel untouched. Report the first failure before that sentinel.
        for (label, ptr, width) in [("physics", physics, 1), ("task", self.status, PHASES)] {
            let mut bytes = vec![255; 4 * self.worlds() * width];
            driver.copy_bytes_d2h(&mut bytes, ptr)?;
            let words = bytes.as_chunks::<4>().0;
            if let Some(i) = words.iter().position(|word| *word != [0; 4]) {
                let code = u32::from_le_bytes(words[i]);
                return Err(format!(
                    "world {} {label} stage {} returned {code}",
                    i / width,
                    i % width
                )
                .into());
            }
        }
        Ok(())
    }
}

fn select(rows: &[f32], width: usize, at: usize, count: usize) -> Vec<f32> {
    rows.chunks_exact(width)
        .flat_map(|row| row[at..at + count].iter().copied())
        .collect()
}

fn replay(
    driver: &CudaDriver,
    interval: &Interval<'_>,
    ports: &Ports,
    graph: &CudaGraph<'_>,
) -> Result<[Vec<f32>; 4]> {
    let n = ports.worlds();
    driver.copy_h2d(ports.values, &vec![f32::NAN; n * VALUES])?;
    driver.copy_h2d(ports.gradient, &vec![f32::NAN; n * RECORD])?;
    driver.copy_bytes_h2d(ports.status, &vec![255; 4 * n * PHASES])?;
    // SAFETY: Both loaded modules and all allocations outlive the graph.
    // Synchronous reads wait for all of the forward and reverse work.
    unsafe { graph.enqueue(CUstream::null())? };
    if let Err(status) = ports.verify_status(driver, interval.status) {
        let seeds = sensor_read(driver, interval, n)?;
        let width = NV + OBSERVATION;
        if let Some(k) = seeds.iter().position(|v| !v.is_finite()) {
            return Err(format!(
                "{status}, nonfinite sensor cotangent in world {} at coordinate {}",
                k / width,
                k % width
            )
            .into());
        }
        return Err(status);
    }
    let mut x = vec![0.; n * INPUT];
    let mut z = vec![0.; n * OUTPUT];
    let mut values = vec![0.; n * VALUES];
    let mut gradient = vec![0.; n * RECORD];
    driver.copy_d2h(&mut x, interval.frames[0].x)?;
    driver.copy_d2h(&mut z, interval.frames.last().ok_or("missing ticks")?.z)?;
    driver.copy_d2h(&mut values, ports.values)?;
    driver.copy_d2h(&mut gradient, ports.gradient)?;
    Ok([
        select(&x, INPUT, STATE + NV, NU),
        select(&z, OUTPUT, STATE, NV),
        values,
        gradient,
    ])
}

fn sensor_read(driver: &CudaDriver, interval: &Interval<'_>, n: usize) -> Result<Vec<f32>> {
    let motion = interval.observation.as_ref().ok_or("missing motion")?;
    let mut v = vec![0.; n * STATE];
    let mut bar = vec![0.; n * OBSERVATION];
    driver.copy_d2h(&mut v, interval.seed)?;
    driver.copy_d2h(&mut bar, motion.cotangent)?;
    let mut input = Vec::with_capacity(n * (NV + OBSERVATION));
    for (s, o) in v
        .as_chunks::<STATE>()
        .0
        .iter()
        .zip(bar.as_chunks::<OBSERVATION>().0.iter())
    {
        input.extend_from_slice(&s[STATE - NV..]);
        input.extend_from_slice(o);
    }
    Ok(input)
}

/// Check the dynamics pullback with a common input seed as well as the
/// end-to-end gradient. The motor controller adds a direct derivative only
/// to the joint positions. Thus the floating base and all velocities must
/// still have exactly the bits of the isolated physics pullback.
fn check_motion(
    driver: &CudaDriver,
    interval: &Interval<'_>,
    physics: CUmodule,
    dir: &Path,
    n: usize,
) -> Result<bool> {
    let mut x = vec![0.; n * INPUT];
    driver.copy_d2h(&mut x, interval.frames[0].x)?;
    let width = NV + OBSERVATION;
    let reference = read(dir, "sensor_seed", n * width)?;
    let expected = read(dir, "grad_cycle", n * RECORD)?;
    let mut state = vec![0.; n * STATE];
    let mut motion = vec![0.; n * OBSERVATION];
    for ((s, o), row) in state
        .as_chunks_mut::<STATE>()
        .0
        .iter_mut()
        .zip(motion.as_chunks_mut::<OBSERVATION>().0.iter_mut())
        .zip(reference.chunks_exact(width))
    {
        s[STATE - NV..].copy_from_slice(&row[..NV]);
        o.copy_from_slice(&row[NV..]);
    }
    let g = super::evaluate_seeded(
        driver,
        physics,
        &x,
        super::Seed::Motion(&state, &motion),
        Rule::Walking,
        4,
    )?;
    for (a, b) in g
        .gradient
        .as_chunks::<DIFF>()
        .0
        .iter()
        .zip(expected.as_chunks::<RECORD>().0.iter())
    {
        Batch::same_bits(&a[..7], &b[..7])?;
        Batch::same_bits(&a[36..STATE], &b[36..STATE])?;
    }
    println!("walking boundary seed: {n} bitwise physics pullbacks passed");
    compare(
        dir,
        "sensor_seed",
        &sensor_read(driver, interval, n)?,
        width,
        &[
            ("direct_v", NV),
            ("qn", 36),
            ("xp", 93),
            ("xq", 124),
            ("cv", 186),
            ("sc", 93),
        ],
    )
}

fn check_transition(dir: &Path, motor: &[f32], warm: &[f32], values: &[f32]) -> Result<()> {
    Batch::same_bits(motor, &read(dir, "motor", motor.len())?)?;
    Batch::same_bits(warm, &read(dir, "warm", warm.len())?)?;
    let reference = read(dir, "cycle", values.len())?;
    // The actor receives its sensor frame before the push. The new state
    // includes that push. Both portions must be repeatable at every lane.
    const SENSOR_AND_STATE: usize = 93 + STATE;
    for (world, (row, expected)) in values
        .as_chunks::<VALUES>()
        .0
        .iter()
        .zip(reference.as_chunks::<VALUES>().0.iter())
        .enumerate()
    {
        Batch::same_bits(
            &row[VALUES - SENSOR_AND_STATE..],
            &expected[VALUES - SENSOR_AND_STATE..],
        )
        .map_err(|error| format!("world {world} actor and state mismatch: {error}"))?;
    }
    println!("walking command, warm start, actor frame and state agree bitwise");
    Ok(())
}

pub(crate) fn check(
    driver: &CudaDriver,
    physics: CUmodule,
    task: CUmodule,
    n: usize,
    source: &Path,
    reference: &Path,
    cases: impl Iterator<Item = OsString>,
) -> Result<()> {
    let mut interval = Interval::new(driver, physics, n, 4)?;
    let ports = &interval.bind_task(task)?;
    let graph = interval.graph(Rule::Walking, Some(ports))?;
    let mut any = false;
    let mut ok = true;
    for case in cases {
        any = true;
        println!("walking cycle {case:?} worlds={n}");
        let dir = reference.join(&case);
        ports.prepare(driver, &source.join(case), &dir)?;
        let first = replay(driver, &interval, ports, &graph)?;
        for (a, b) in first.iter().zip(replay(driver, &interval, ports, &graph)?) {
            Batch::same_bits(a, &b)?;
        }
        let [motor, warm, values, gradient] = first;
        ok &= check_motion(driver, &interval, physics, &dir, n)?;
        check_transition(&dir, &motor, &warm, &values)?;
        ok &= compare(
            &dir,
            "cycle",
            &values,
            VALUES,
            &[
                ("terms", 23),
                ("penalty", 1),
                ("total", 1),
                ("termination", 1),
                ("critic", 170),
                ("sensor", 93),
                ("position", 36),
                ("velocity", 35),
            ],
        )?;
        ok &= compare(
            &dir,
            "grad_cycle",
            &gradient,
            RECORD,
            &[
                ("q", 36),
                ("v", 35),
                ("previous", 29),
                ("action", 29),
                ("history", 2),
            ],
        )?;
    }
    if !ok || !any {
        return Err("walking cycle mismatch or empty input".into());
    }
    Ok(())
}
