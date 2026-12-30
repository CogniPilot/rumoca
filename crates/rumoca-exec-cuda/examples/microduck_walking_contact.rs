// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Replay native walking substeps with recorded inputs or a resident Modelica policy.

#[allow(unsafe_code)]
mod estimate;
#[allow(unsafe_code)]
mod learner;
mod linear_launch;
#[allow(unsafe_code)]
mod microduck_walking_contact {
    pub(super) mod advance;
    pub(super) mod branches;
    pub(super) mod dynamics;
    pub(super) mod episodes;
    pub(super) mod mesh;
    pub(super) mod servo;
    pub(super) mod training;
    pub(super) mod verify;
}
#[path = "backlash/packed.rs"]
mod packed;
#[allow(unsafe_code)]
mod pollen;
mod resident_limits;

use microduck_walking_contact::{
    advance, branches, dynamics, episodes, mesh, servo, training, verify,
};
use rumoca_exec_cuda::{
    CUdeviceptr, CUfunction, CudaDriver, CudaGraphStage, CudaKernelArgument as Arg, CudaKernelStage,
};
use std::{
    error::Error,
    fs,
    io::{Read, Seek, SeekFrom},
    ops::Range,
    path::Path,
};

type Result<T> = std::result::Result<T, Box<dyn Error>>;

// Recorded-control replays infer their width from the reset history.
fn worlds() -> u32 {
    resident_limits::config().worlds
}

const GEOMS: usize = 73;
const BODIES: usize = 18;
const JOINTS: usize = 16;
const BRANCHES: usize = 4;
const POSITIONS: usize = 22;
const FEET: usize = 2;

struct Trace<'a>(&'a Path);

impl Trace<'_> {
    fn words(&self, name: &str) -> Result<Vec<u8>> {
        let bytes = fs::read(self.0.join(format!("{name}.bin")))?;
        if !bytes.len().is_multiple_of(4) {
            return Err(format!("invalid field {name}").into());
        }
        Ok(bytes)
    }

    fn indices(&self, name: &str) -> Result<Vec<i32>> {
        let bytes = self.words(name)?;
        Ok(bytes
            .as_chunks::<4>()
            .0
            .iter()
            .map(|&v| i32::from_le_bytes(v))
            .collect())
    }

    fn ints(&self, name: &str, len: usize) -> Result<Vec<i32>> {
        let values = self.indices(name)?;
        if values.len() != len {
            return Err(format!("{name}: expected {len} integers, found {}", values.len()).into());
        }
        Ok(values)
    }

    fn floats(&self, name: &str) -> Result<Vec<f32>> {
        Self::decode(name, &self.words(name)?)
    }

    fn decode(name: &str, bytes: &[u8]) -> Result<Vec<f32>> {
        let values: Vec<_> = bytes
            .as_chunks::<4>()
            .0
            .iter()
            .map(|&v| f32::from_le_bytes(v))
            .collect();
        if !values.iter().all(|v| v.is_finite()) {
            return Err(format!("nonfinite {name}").into());
        }
        Ok(values)
    }

    fn reals(&self, name: &str, len: usize) -> Result<Vec<f32>> {
        self.real_range(name, len, 0..len)
    }

    fn real_range(&self, name: &str, len: usize, range: Range<usize>) -> Result<Vec<f32>> {
        let mut file = fs::File::open(self.0.join(format!("{name}.bin")))?;
        let bytes = file.metadata()?.len();
        if bytes != (len * 4) as u64 || range.start > range.end || range.end > len {
            return Err(format!(
                "{name}: expected {len} floats for {range:?}, found {bytes} bytes"
            )
            .into());
        }
        file.seek(SeekFrom::Start((range.start * 4) as u64))?;
        let mut data = vec![0u8; range.len() * 4];
        file.read_exact(&mut data)?;
        Self::decode(name, &data)
    }

    fn soles(&self) -> Result<[i32; FEET]> {
        let pairs = self.ints("nxn_geom_pair_filtered", 12)?;
        let types = self.ints("geom_type", GEOMS)?;
        if types[0] != 0
            || types[1..].iter().any(|&kind| kind != 7)
            || self.ints("nxn_pairid_filtered", 12)? != [-1; 12]
        {
            return Err("expected implicit plane and mesh pairs".into());
        }
        let soles: [i32; FEET] = pairs
            .as_chunks::<2>()
            .0
            .iter()
            .filter(|p| p[0] == 0)
            .map(|p| p[1])
            .collect::<Vec<_>>()
            .try_into()
            .map_err(|_| "expected two sole pairs")?;
        if !(0 < soles[0] && soles[0] < soles[1] && soles[1] < GEOMS as i32) {
            return Err("unexpected walking sole pairs".into());
        }
        for key in ["geom_margin", "geom_gap", "geom_adhesion"] {
            if self.reals(key, GEOMS)?.iter().any(|&x| x != 0.) {
                return Err(format!("flat walking requires zero {key}").into());
            }
        }
        Ok(soles)
    }
}

fn upload(driver: &CudaDriver, bytes: &[u8]) -> Result<CUdeviceptr> {
    let ptr = driver.alloc_bytes(bytes.len())?;
    driver.copy_bytes_h2d(ptr, bytes)?;
    Ok(ptr)
}

fn upload32(driver: &CudaDriver, values: &[i32]) -> Result<CUdeviceptr> {
    upload(
        driver,
        &values
            .iter()
            .flat_map(|v| v.to_ne_bytes())
            .collect::<Vec<_>>(),
    )
}

fn upload64(driver: &CudaDriver, values: &[i64]) -> Result<CUdeviceptr> {
    upload(
        driver,
        &values
            .iter()
            .flat_map(|v| v.to_ne_bytes())
            .collect::<Vec<_>>(),
    )
}

fn real(driver: &CudaDriver, values: &[f32]) -> Result<CUdeviceptr> {
    let ptr = driver.alloc::<f32>(values.len())?;
    driver.copy_h2d(ptr, values)?;
    Ok(ptr)
}

fn read(driver: &CudaDriver, ptr: CUdeviceptr, n: usize) -> Result<Vec<f32>> {
    let mut result = vec![0.; n];
    driver.copy_d2h(&mut result, ptr)?;
    Ok(result)
}

struct Buffers {
    samples: usize,
    row_capacity: usize,
    body_mass: CUdeviceptr,
    body_subtreemass: CUdeviceptr,
    body_inertia: CUdeviceptr,
    body_ipos: CUdeviceptr,
    body_iquat: CUdeviceptr,
    body_invweight0: CUdeviceptr,
    dof_armature: CUdeviceptr,
    dof_invweight0: CUdeviceptr,
    geom_friction: CUdeviceptr,
    timestep: CUdeviceptr,
    impratio_invsqrt: CUdeviceptr,
    actuation: servo::Actuation,
    worlds: usize,
    cursor: CUdeviceptr,
    reset: CUdeviceptr,
    warm: CUdeviceptr,
    soles: [i32; FEET],
    xpos: CUdeviceptr,
    xquat: CUdeviceptr,
    xanchor: CUdeviceptr,
    xaxis: CUdeviceptr,
    qpos: CUdeviceptr,
    velocity: CUdeviceptr,
    spatial: CUdeviceptr,
    smooth: CUdeviceptr,
    rows: CUdeviceptr,
    advanced: CUdeviceptr,
    geom_pos: CUdeviceptr,
    geom_quat: CUdeviceptr,
    contacts: CUdeviceptr,
    material: CUdeviceptr,
    status: CUdeviceptr,
}

impl Buffers {
    fn new(driver: &CudaDriver, trace: &Trace, servo: Option<&Path>, policy: bool) -> Result<Self> {
        let episodes = episodes::Episodes::new(trace.indices("reset")?)?;
        if policy {
            training::validate(&episodes)?;
        }
        Self::allocate(driver, trace, servo, policy, episodes, 64)
    }

    fn allocate(
        driver: &CudaDriver,
        trace: &Trace,
        servo: Option<&Path>,
        policy: bool,
        episodes: episodes::Episodes,
        row_capacity: usize,
    ) -> Result<Self> {
        let samples = episodes.reset.len();
        if !matches!(row_capacity, 64 | 128) || samples > u32::MAX as usize / (row_capacity * 28) {
            return Err("invalid body-frame batch size".into());
        }
        let input = |key, n| real(driver, &trace.reals(key, n)?);
        let bodies = samples * BODIES;
        Ok(Self {
            samples,
            row_capacity,
            body_mass: input("body_mass", bodies)?,
            body_subtreemass: input("body_subtreemass", bodies)?,
            body_inertia: input("body_inertia", bodies * 3)?,
            body_ipos: input("body_ipos", bodies * 3)?,
            body_iquat: input("body_iquat", bodies * 4)?,
            body_invweight0: input("body_invweight0", bodies * 2)?,
            dof_armature: input("dof_armature", samples * 21)?,
            dof_invweight0: input("dof_invweight0", samples * 21)?,
            geom_friction: input("geom_friction", samples * GEOMS * 3)?,
            timestep: input("timestep", 1)?,
            impratio_invsqrt: input("impratio_invsqrt", 1)?,
            actuation: servo::Actuation::new(driver, trace, &episodes, servo, policy)?,
            worlds: episodes.worlds,
            cursor: upload32(driver, &[0])?,
            reset: upload32(driver, &episodes.reset)?,
            warm: episodes.state(driver, trace, "qacc_warmstart", 21)?,
            soles: trace.soles()?,
            xpos: driver.alloc::<f32>(samples * BODIES * 3)?,
            xquat: driver.alloc::<f32>(samples * BODIES * 4)?,
            xanchor: driver.alloc::<f32>(samples * JOINTS * 3)?,
            xaxis: driver.alloc::<f32>(samples * JOINTS * 3)?,
            qpos: episodes.state(driver, trace, "qpos", POSITIONS)?,
            velocity: episodes.state(driver, trace, "qvel", 21)?,
            spatial: driver.alloc::<f32>(samples * 21 * 26)?,
            smooth: driver.alloc::<f32>(samples * 219)?,
            rows: driver.alloc::<f32>(samples * row_capacity * 28)?,
            advanced: driver.alloc::<f32>(samples * (129 + row_capacity))?,
            geom_pos: driver.alloc::<f32>(samples * GEOMS * 3)?,
            geom_quat: driver.alloc::<f32>(samples * GEOMS * 4)?,
            contacts: driver.alloc::<f32>(samples * FEET * 56)?,
            material: driver.alloc::<f32>(samples * FEET * 14)?,
            status: upload32(driver, &[0])?,
        })
    }

    fn geometry_arguments(&self, driver: &CudaDriver, trace: &Trace) -> Result<Vec<Arg>> {
        use Arg::{Address, Unsigned};
        let parent = trace.ints("geom_bodyid", GEOMS)?;
        if parent.iter().any(|&id| !(0..BODIES as i32).contains(&id)) {
            return Err("invalid parent body".into());
        }
        let input = |key, n| real(driver, &trace.reals(key, n)?);
        Ok(vec![
            Address(upload32(driver, &parent)?),
            Address(input("geom_pos", GEOMS * 3)?),
            Address(input("geom_quat", GEOMS * 4)?),
            Address(self.xpos),
            Address(self.xquat),
            Address(self.geom_pos),
            Address(self.geom_quat),
            Address(self.status),
            Address(self.cursor),
            Unsigned(self.worlds as u32),
        ])
    }

    fn contact_arguments(&self, driver: &CudaDriver, trace: &Trace) -> Result<Vec<Arg>> {
        use Arg::{Address, Unsigned};
        let hulls = mesh::Hulls::load(trace, self.soles)?;
        let input = |key, n| real(driver, &trace.reals(key, n)?);
        Ok(vec![
            Address(upload32(driver, &self.soles)?),
            Address(self.geom_pos),
            Address(self.geom_quat),
            Address(real(driver, &hulls.vertex)?),
            Address(upload64(driver, &hulls.neighbor)?),
            Address(upload64(driver, &hulls.face_count)?),
            Address(real(driver, &hulls.normal)?),
            Address(upload64(driver, &hulls.corner_count)?),
            Address(real(driver, &hulls.corners)?),
            Address(upload32(driver, &trace.ints("geom_priority", GEOMS)?)?),
            Address(upload32(driver, &trace.ints("geom_condim", GEOMS)?)?),
            Address(self.geom_friction),
            Address(input("geom_solref", GEOMS * 2)?),
            Address(input("geom_solimp", GEOMS * 5)?),
            Address(input("geom_adhesion", GEOMS)?),
            Address(input("geom_margin", GEOMS)?),
            Address(input("geom_gap", GEOMS)?),
            Address(self.contacts),
            Address(self.material),
            Address(self.status),
            Address(self.cursor),
            Unsigned(self.worlds as u32),
        ])
    }

    fn check_execution(&self, driver: &CudaDriver) -> Result<()> {
        let mut cursor = [0; 4];
        driver.copy_bytes_d2h(&mut cursor, self.cursor)?;
        if u32::from_ne_bytes(cursor) as usize != self.samples {
            return Err("incomplete physics replay".into());
        }
        let mut status = [0; 4];
        driver.copy_bytes_d2h(&mut status, self.status)?;
        let stage = i32::from_ne_bytes(status);
        if stage != 0 {
            return Err(format!("walking graph failed at stage {stage}").into());
        }
        Ok(())
    }
}

fn kernel<'a>(
    function: CUfunction,
    count: usize,
    width: u32,
    arguments: &'a [Arg],
    predecessors: &'a [usize],
) -> CudaGraphStage<'a> {
    CudaGraphStage::Kernel(CudaKernelStage {
        function,
        grid: [(count as u32).div_ceil(width), 1, 1],
        block: [width, 1, 1],
        shared_bytes: 0,
        arguments,
        predecessors,
    })
}

fn main() -> Result<()> {
    linear_launch::replay(run)
}

fn run() -> Result<()> {
    let args: Vec<_> = resident_limits::args().collect();
    if args.first().is_some_and(|arg| arg == "pollen") {
        return pollen::run(&args);
    }
    if !matches!(args.len(), 2 | 3 | 5) {
        return Err("usage: microduck_walking_contact [--walking-newton PATH] CUBIN TRACE_DIRECTORY [SERVO_CUBIN [POLICY_BUILD TIMING_SAMPLES]]".into());
    }
    let trace = Trace(Path::new(&args[1]));
    if resident_limits::config().atomic_scatter {
        let count = args
            .get(4)
            .ok_or("atomic comparison requires a timed policy update")?;
        training::require_baseline(
            &trace,
            count.to_str().ok_or("expected a timing count")?.parse()?,
        )?;
    }
    let driver = resident_limits::driver()?;
    let module = driver.load_cubin(Path::new(&args[0]))?;
    let newton = match resident_limits::config().walking_newton.as_deref() {
        Some(path) => driver.load_cubin(path)?,
        None => module,
    };
    let batch = Buffers::new(&driver, &trace, args.get(2).map(Path::new), args.len() == 5)?;
    with_stages(&driver, module, newton, &batch, &trace, |stages| {
        if let Some(build) = args.get(3) {
            let samples = args[4].to_str().ok_or("expected a timing count")?.parse()?;
            return training::run(&driver, &trace, &batch, &stages, Path::new(build), samples);
        }
        let physics = Physics::build(&driver, &stages)?;
        run_ticks(&driver, &batch, &physics)?;
        compare(&driver, &trace, &batch)
    })
}

fn compare(driver: &CudaDriver, trace: &Trace, batch: &Buffers) -> Result<()> {
    batch.actuation.compare(driver, trace, batch.samples)?;
    verify::compare(driver, trace, batch)?;
    dynamics::compare(batch, driver, trace)?;
    dynamics::compare_rows(batch, driver, trace)?;
    advance::compare(batch, driver, trace)
}

struct Physics<'d> {
    graph: rumoca_exec_cuda::CudaGraph<'d>,
    boundary: Option<rumoca_exec_cuda::CudaGraph<'d>>,
}

#[allow(unsafe_code)]
impl<'d> Physics<'d> {
    fn build(driver: &'d CudaDriver, stages: &PhysicsStages<'_>) -> Result<Self> {
        let PhysicsStages {
            prefix,
            held,
            forces,
            forward,
            motor,
            integration,
        } = *stages;
        // Recorded controls keep the original replay order and reuse the prefix
        // when refreshing the gearbox at a policy boundary.
        let graph = unsafe { driver.build_graph_sections(&[prefix, motor, forces, integration])? };
        let boundary = if held.is_empty() {
            None
        } else {
            Some(unsafe {
                driver.build_graph_sections(&[
                    prefix,
                    held,
                    forces,
                    forward,
                    motor,
                    forces,
                    integration,
                ])?
            })
        };
        Ok(Self { graph, boundary })
    }

    fn tick(&self, batch: &Buffers, tick: usize, stream: rumoca_exec_cuda::CUstream) -> Result<()> {
        let selected = match (&self.boundary, &batch.actuation.servo) {
            (Some(graph), Some(servo)) if servo.forward[tick] => graph,
            _ => &self.graph,
        };
        unsafe { selected.enqueue(stream)? };
        Ok(())
    }
}

struct PhysicsStages<'a> {
    prefix: &'a [CudaGraphStage<'a>],
    held: &'a [CudaGraphStage<'a>],
    forces: &'a [CudaGraphStage<'a>],
    forward: &'a [CudaGraphStage<'a>],
    motor: &'a [CudaGraphStage<'a>],
    integration: &'a [CudaGraphStage<'a>],
}

fn with_stages(
    driver: &CudaDriver,
    module: rumoca_exec_cuda::CUmodule,
    newton: rumoca_exec_cuda::CUmodule,
    batch: &Buffers,
    trace: &Trace,
    replay: impl FnOnce(PhysicsStages<'_>) -> Result<()>,
) -> Result<()> {
    let branches = branches::arguments(batch, driver, trace)?;
    let geometry = batch.geometry_arguments(driver, trace)?;
    let contact = batch.contact_arguments(driver, trace)?;
    let spatial = dynamics::spatial(batch, trace)?;
    let smooth = dynamics::smooth(batch, driver, trace)?;
    let rows = dynamics::rows(batch, driver, trace)?;
    let solver = advance::Solver::new(driver, newton, batch, trace)?;
    let forward = solver.solve()?;
    let n = batch.worlds;
    let next = [Arg::Address(batch.cursor), Arg::Unsigned(n as u32)];
    let servo = batch.actuation.arguments(batch);
    let prefix = [
        kernel(
            driver.get_function(module, "MicroDuckBranches")?,
            n * BRANCHES,
            256,
            &branches,
            &[],
        ),
        kernel(
            driver.get_function(module, "MicroDuckGeometry")?,
            n * GEOMS,
            256,
            &geometry,
            &[0],
        ),
        kernel(
            driver.get_function(module, "MicroDuckWalkingContact")?,
            n * FEET,
            256,
            &contact,
            &[1],
        ),
        kernel(
            driver.get_function(module, "MicroDuckSpatial")?,
            n * 32,
            32,
            &spatial,
            &[0],
        ),
    ];
    let smooth_fn = driver.get_function(module, "MicroDuckDynamics")?;
    let rows_fn = driver.get_function(module, "MicroDuckRows")?;
    let forces = [
        kernel(smooth_fn, n * 64, 64, &smooth, &[]),
        kernel(rows_fn, n * 256, 256, &rows, &[]),
    ];
    let mut integration = solver.integrate(forward.clone(), &next)?;
    if batch.samples == batch.worlds {
        // The online integrator reuses its input slot. A replay advances its cursor.
        integration.pop();
    }
    let actuation = &batch.actuation;
    let motor: Vec<_> = actuation
        .servo
        .iter()
        .map(|s| kernel(s.function, n, 128, &servo, &[]))
        .collect();
    let held_args = [
        Arg::Address(actuation.control),
        Arg::Address(actuation.dry),
        Arg::Address(actuation.damping),
        Arg::Address(batch.cursor),
        Arg::Unsigned(n as u32),
    ];
    let held: Vec<_> = actuation
        .servo
        .iter()
        .map(|s| kernel(s.held, n, 128, &held_args, &[]))
        .collect();
    replay(PhysicsStages {
        prefix: &prefix,
        held: &held,
        forces: &forces,
        forward: &forward,
        motor: &motor,
        integration: &integration,
    })
}

fn run_ticks(driver: &CudaDriver, batch: &Buffers, physics: &Physics<'_>) -> Result<()> {
    let stream = driver.stream_create()?;
    let n = batch.worlds;
    let ticks = batch.samples / n;
    for tick in 0..ticks {
        physics.tick(batch, tick, stream)?;
    }
    driver.stream_synchronize(stream)?;
    driver.stream_destroy(stream)?;
    batch.check_execution(driver)?;
    println!("Replayed {ticks} physics ticks in {n} worlds with device state carry");
    Ok(())
}
