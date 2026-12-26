//! Replay the native sparse Newton initialization using pinned Warp inputs.

#![allow(unsafe_code)]

#[path = "common"]
mod common {
    pub(super) mod scatter;
}
mod estimate;
mod mjlab_learner;
#[path = "hosted_policy_actor"]
mod hosted_policy_actor {
    pub(super) mod learner;
}
mod resident_limits;
#[path = "sonic_convex_gjk"]
mod sonic_convex_gjk {
    pub(super) mod geometry;
    pub(super) mod launch;
}
#[path = "sonic_free_prefix"]
mod sonic_free_prefix {
    pub(super) mod inertia_abi;
    pub(super) mod policy_bridge {
        pub(crate) mod mapping;
    }
    pub(super) mod resident;
    pub(super) mod warp_abi;
}
mod sonic_newton_init {
    pub(super) mod actuation;
    pub(super) mod collision;
    pub(super) mod contact_rows;
    pub(super) mod convergence;
    pub(super) mod cooperative_search;
    pub(super) mod dynamics;
    pub(super) mod euler;
    pub(super) mod force_transpose;
    pub(super) mod gradient;
    pub(super) mod gradient_scatter;
    pub(super) mod gradient_update;
    pub(super) mod hessian;
    pub(super) mod iteration;
    pub(super) mod line;
    pub(super) mod policy;
    pub(super) mod ray;
    pub(super) mod rollout;
    pub(super) mod row_update;
    pub(super) mod scatter_capacity;
    pub(super) mod search;
    pub(super) mod setup;
    pub(super) mod warp_release;
}

use hosted_policy_actor::learner;
use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaGraphSection, CudaGraphStage,
    CudaKernelArgument as Arg, CudaKernelStage,
};
use sonic_free_prefix::{
    inertia_abi,
    resident::{self, DOFS, MASS_ENTRIES as MASS},
    warp_abi,
};
use sonic_newton_init::{
    actuation, collision, contact_rows, convergence, cooperative_search, dynamics, euler,
    force_transpose, gradient, gradient_scatter, gradient_update, hessian, iteration, line, policy,
    ray, rollout, row_update, scatter_capacity, search, setup, warp_release::WarpRelease,
};
use std::{error::Error, ffi::OsString, fs, path::Path};

type Result<T> = std::result::Result<T, Box<dyn Error>>;
type Layout = &'static [(&'static str, usize)];

const ROWS: usize = 448;
const SPARSE: usize = 10640;
const WORD: usize = 4;
const GATHER: usize = 1247;
const BLOCK: u32 = 256;
const UNWRITTEN: u32 = 0x7fc0_42fe;

fn worlds() -> u32 {
    resident_limits::config().worlds
}

fn world_count() -> usize {
    worlds() as usize
}

fn row_cells() -> usize {
    world_count() * ROWS
}

fn gradient_cells() -> usize {
    world_count() * DOFS
}

struct Source<'a> {
    root: &'a Path,
    device: &'a CudaDriver,
    standalone: bool,
    warp_release: WarpRelease,
    row_budget: u32,
    contact_budget: u32,
    atomic_scatter: bool,
    capacities: scatter_capacity::Capacities,
    peaks: Option<CUdeviceptr>,
    direct_scatter: Option<CUmodule>,
}

impl<'a> Source<'a> {
    fn strided_layout(&self, module: CUmodule, name: &str) -> Result<bool> {
        let live = resident_limits::config().mjlab_live_worlds.is_some();
        let marker = self.device.optional_global_u32(module, name)?;
        match marker {
            Some(1) => Ok(true),
            None if !live => Ok(false),
            _ => Err(format!("expected {name}=1, got {marker:?}").into()),
        }
    }

    fn new(
        root: &'a Path,
        device: &'a CudaDriver,
        capacities: scatter_capacity::Capacities,
        calibrate: bool,
    ) -> Result<Self> {
        let standalone = root.join("standalone_rollout").try_exists()?;
        let config = resident_limits::config();
        let warp_release = WarpRelease::for_run(config)?;
        let atomic_scatter = config.atomic_scatter;
        if atomic_scatter {
            // xtask submits MJLab atomic samples only after the ordered process
            // succeeds. Hosted PPO stores its timing and update module on disk.
            let timed_replay = if config.mjlab_update.is_empty() {
                root.join("native_ns.bin").is_file() && root.join("policy_update.cubin").is_file()
            } else {
                config.mjlab_samples.is_some() && !config.mjlab_recorded_physics
            };
            if !(standalone
                && root.join("fused_scatter").is_file()
                && root.join("direct_scatter").is_file()
                && timed_replay)
            {
                return Err(
                    "atomic scatter needs a completed deterministic fused PPO replay".into(),
                );
            }
        }
        let direct_scatter = if root.join("direct_scatter").try_exists()? {
            if !standalone || !root.join("warp_gradient").try_exists()? {
                return Err("direct scatter requires a standalone warp gradient deployment".into());
            }
            if atomic_scatter {
                println!("Timing FP32 Hessian and force atomics with sparse row scheduling");
            } else {
                println!("Using direct binned scatter for scalar contributions");
            }
            Some(device.load_cubin(&root.join("gradient_scatter.cubin"))?)
        } else {
            None
        };
        let mut source = Self {
            root,
            device,
            standalone,
            warp_release,
            row_budget: iteration::Budget::Rows.live(config, ROWS as u32)?,
            contact_budget: iteration::Budget::Contacts.live(config, ROWS as u32)?,
            atomic_scatter,
            capacities,
            peaks: None,
            direct_scatter,
        };
        if calibrate {
            source.peaks = Some(source.upload(&[[0; 4]; 3], 0)?);
        }
        Ok(source)
    }

    fn reference<T>(&self, prepare: impl FnOnce() -> Result<T>) -> Result<Option<T>> {
        (!self.standalone).then(prepare).transpose()
    }

    fn witness<const WIDTH: usize>(&self, name: &str, cells: usize) -> Result<Vec<[u8; WIDTH]>> {
        if self.standalone {
            return Ok(Vec::new());
        }
        self.words(name, cells)
    }

    fn input(&self, name: &str, width: usize) -> Result<CUdeviceptr> {
        let cells = width * world_count();
        if self.standalone {
            // Rollout initializes every replica at the first state, after graph construction.
            self.output(cells)
        } else {
            self.upload(&self.words::<WORD>(name, cells)?, 0)
        }
    }

    fn fixed_input(&self, name: &str, width: usize) -> Result<CUdeviceptr> {
        let data = self.words::<WORD>(name, rollout::STEPS * width)?;
        if self.standalone {
            // The rollout validates the constant connection mask and zero
            // applied force before any graph runs.
            self.upload(&data[..width].repeat(world_count()), 0)
        } else {
            self.upload(&data, 0)
        }
    }

    fn words<const WIDTH: usize>(&self, name: &str, cells: usize) -> Result<Vec<[u8; WIDTH]>> {
        let bytes = fs::read(self.root.join(format!("{name}.bin")))?;
        let (words, rest) = bytes.as_chunks();
        if !rest.is_empty() || words.len() != cells {
            return Err(format!("wrong word count for {name}").into());
        }
        Ok(words.to_vec())
    }

    fn upload<const WIDTH: usize>(
        &self,
        cells: &[[u8; WIDTH]],
        tail: usize,
    ) -> Result<CUdeviceptr> {
        let mut bytes = Vec::with_capacity((cells.len() + tail) * WIDTH);
        bytes.extend_from_slice(cells.as_flattened());
        bytes.resize((cells.len() + tail) * WIDTH, 0);
        let address = self.device.alloc_bytes(bytes.len())?;
        self.device.copy_bytes_h2d(address, &bytes)?;
        Ok(address)
    }

    fn field<const WIDTH: usize>(&self, name: &str, cells: usize) -> Result<Arg> {
        Ok(Arg::Address(
            self.upload::<WIDTH>(&self.words(name, cells)?, 0)?,
        ))
    }

    fn output(&self, cells: usize) -> Result<CUdeviceptr> {
        self.upload(&vec![UNWRITTEN.to_le_bytes(); cells], 0)
    }

    fn upload_narrow(&self, words: &[[u8; 8]]) -> Result<CUdeviceptr> {
        // The standalone arithmetic stages widened these signed topology words.
        let values: Vec<_> = words
            .iter()
            .map(|&word| (i64::from_le_bytes(word) as i32).to_le_bytes())
            .collect();
        self.upload(&values, 0)
    }
}

struct Routing {
    always_constrained: bool,
    counts: contact_rows::prefix::Counts,
    active: Vec<[u8; 8]>,
    equalities: Vec<[u8; 4]>,
    frictions: Vec<[u8; 4]>,
    row_starts: Vec<[u8; 4]>,
    entries: Vec<[u8; 8]>,
    columns: Vec<[u8; 8]>,
    mass_starts: Vec<[u8; 8]>,
    mass_entries: Vec<[u8; 8]>,
}

impl Routing {
    fn read(source: &Source<'_>) -> Result<Self> {
        let worlds = world_count();
        let layout = Self {
            always_constrained: contact_rows::prefix::always_constrained(source)?,
            counts: contact_rows::prefix::Counts::allocate(source)?,
            active: source.witness("nefc", worlds)?,
            equalities: source.witness("ne", worlds)?,
            frictions: source.witness("nf", worlds)?,
            row_starts: source.witness("J_rowadr", worlds * ROWS)?,
            entries: source.witness("J_rownnz", worlds * ROWS)?,
            columns: source.witness("J_colind", worlds * SPARSE)?,
            mass_starts: source.words("mass_product_rowadr", DOFS + 1)?,
            mass_entries: source.words("mass_product_gather", GATHER)?,
        };
        if source.standalone && !layout.always_constrained {
            return Err(
                "standalone rollout needs permanent friction and live constraint owners".into(),
            );
        }
        layout.validate()?;
        Ok(layout)
    }

    fn validate(&self) -> Result<()> {
        let starts: Vec<_> = self
            .mass_starts
            .iter()
            .map(|&word| i64::from_le_bytes(word))
            .collect();
        if starts.first() != Some(&0)
            || starts.last() != Some(&(GATHER as i64))
            || !starts.is_sorted()
            || self.mass_entries.iter().any(|&word| {
                let entry = u64::from_le_bytes(word);
                (entry >> 32) >= MASS as u64 || (entry & u32::MAX as u64) >= DOFS as u64
            })
        {
            return Err("invalid packed mass product topology".into());
        }
        for (world, &word) in self.active.iter().enumerate() {
            let active = usize::try_from(i64::from_le_bytes(word))?;
            if active > ROWS {
                return Err("Newton active rows exceed capacity".into());
            }
            let equalities = usize::try_from(i32::from_le_bytes(self.equalities[world]))?;
            let frictions = usize::try_from(i32::from_le_bytes(self.frictions[world]))?;
            if equalities + frictions > active {
                return Err("Newton row classes exceed the active prefix".into());
            }
            for row in world * ROWS..world * ROWS + active {
                self.validate_sparse_row(world, row)?;
            }
        }
        Ok(())
    }

    fn validate_sparse_row(&self, world: usize, row: usize) -> Result<()> {
        let first = usize::try_from(i32::from_le_bytes(self.row_starts[row]))?;
        let count = usize::try_from(i64::from_le_bytes(self.entries[row]))?;
        if count > DOFS || first.checked_add(count).is_none_or(|end| end > SPARSE) {
            return Err("sparse Jacobian row is outside the archive".into());
        }
        let column = world * SPARSE + first;
        if self.columns[column..column + count]
            .iter()
            .any(|&word| u64::from_le_bytes(word) >= DOFS as u64)
        {
            return Err("invalid velocity coordinate in sparse Jacobian row".into());
        }
        Ok(())
    }

    fn rows(&self, world: usize) -> usize {
        i64::from_le_bytes(self.active[world]) as usize
    }

    fn initially_done(&self, world: usize) -> bool {
        !self.always_constrained && self.rows(world) == 0
    }
}

struct State {
    mass_matrix: CUdeviceptr,
    smooth_force: CUdeviceptr,
    smooth_acceleration: CUdeviceptr,
    pose: Option<euler::Pose>,
    warmstart: CUdeviceptr,
    acceleration: CUdeviceptr,
    mass_acceleration: CUdeviceptr,
    residual: CUdeviceptr,
    row_force: CUdeviceptr,
    row_state: CUdeviceptr,
    rows: contact_rows::Parameters,
}

struct SparseBuffers {
    jacobian: CUdeviceptr,
    columns: CUdeviceptr,
    columns_word: CUdeviceptr,
    width: CUdeviceptr,
    width_word: CUdeviceptr,
    start: CUdeviceptr,
    start_wide: CUdeviceptr,
    active: CUdeviceptr,
    active_word: CUdeviceptr,
    groups: Option<contact_rows::allocation::GroupTables>,
}

impl SparseBuffers {
    fn upload(
        source: &Source<'_>,
        routing: &Routing,
        contacts: Option<&contact_rows::Layout>,
    ) -> Result<Self> {
        // The row owner reads a fixed-width input view at each sparse row start.
        if contact_rows::prefix::enabled(source) {
            return contact_rows::prefix::allocate_sparse(source, routing, contacts);
        }
        let mut jacobian = source.words::<4>("J", world_count() * SPARSE)?;
        let mut columns = routing.columns.clone();
        if let Some(layout) = contacts.filter(|_| contact_rows::live_jacobian(source)) {
            layout.seed_jacobian(routing, &mut jacobian, &mut columns);
        }
        let mut starts = routing.row_starts.clone();
        let mut widths = routing.entries.clone();
        let live = contacts.filter(|_| contact_rows::allocation::enabled(source));
        if let Some(layout) = live {
            layout.seed_allocation(&mut starts, &mut widths);
        }
        let start_wide: Vec<_> = starts
            .iter()
            .map(|&word| i64::from(i32::from_le_bytes(word)).to_le_bytes())
            .collect();
        let active = if live.is_some() {
            vec![(-1_i64).to_le_bytes(); world_count()]
        } else {
            routing.active.clone()
        };
        Ok(Self {
            jacobian: source.upload(&jacobian, DOFS)?,
            columns: source.upload(&columns, DOFS)?,
            columns_word: source.upload_narrow(&columns)?,
            width: source.upload(&widths, 0)?,
            width_word: source.upload_narrow(&widths)?,
            start: source.upload(&starts, 0)?,
            start_wide: source.upload(&start_wide, 0)?,
            active: source.upload(&active, 0)?,
            active_word: source.upload_narrow(&active)?,
            groups: contact_rows::allocation::GroupTables::upload(source, routing, live)?,
        })
    }

    fn groups(&self) -> Result<&contact_rows::allocation::GroupTables> {
        self.groups
            .as_ref()
            .ok_or("missing sparse constraint group tables".into())
    }
}

impl State {
    fn allocate(source: &Source<'_>, contacts: Option<&contact_rows::Layout>) -> Result<Self> {
        let worlds = world_count();
        let actuation = source.root.join("actuation.cubin").is_file();
        let smooth_force = if actuation {
            source.output(worlds * DOFS)?
        } else if source.root.join("qfrc_smooth.bin").is_file() {
            source.upload(&source.words::<4>("qfrc_smooth", worlds * DOFS)?, 0)?
        } else {
            0
        };
        let smooth_acceleration = if actuation {
            source.output(worlds * DOFS)?
        } else {
            source.upload(&source.words::<4>("qacc_smooth", worlds * DOFS)?, 0)?
        };
        Ok(Self {
            mass_matrix: if dynamics::enabled(source) {
                source.output(worlds * MASS)?
            } else {
                source.upload(&source.words::<4>("M", worlds * MASS)?, 0)?
            },
            smooth_force,
            smooth_acceleration,
            pose: euler::Pose::read(source)?,
            warmstart: source.input("qacc_warmstart", DOFS)?,
            acceleration: source.output(worlds * DOFS)?,
            mass_acceleration: source.output(worlds * DOFS)?,
            residual: source.output(worlds * ROWS)?,
            row_force: source.output(worlds * ROWS)?,
            row_state: source.output(worlds * ROWS)?,
            rows: contact_rows::Parameters::upload(source, contacts)?,
        })
    }

    fn arguments(
        &self,
        source: &Source<'_>,
        routing: &Routing,
        sparse: &SparseBuffers,
    ) -> Result<[Vec<Arg>; 4]> {
        use Arg::{Address, Unsigned};
        let active = sparse.active;
        let acceleration = vec![
            Address(self.smooth_acceleration),
            Address(self.warmstart),
            Address(active),
            Address(self.acceleration),
            Unsigned(1),
            Unsigned(1),
            Unsigned(worlds()),
        ];
        let mass = vec![
            Address(self.mass_matrix),
            Address(source.upload(&routing.mass_starts, 0)?),
            Address(source.upload(&routing.mass_entries, 0)?),
            Address(self.acceleration),
            Address(active),
            Address(self.mass_acceleration),
            Unsigned(worlds()),
        ];
        let residual = vec![
            Address(sparse.jacobian),
            Address(sparse.columns),
            Address(sparse.start),
            Address(sparse.width),
            Address(self.acceleration),
            Address(active),
            Address(self.rows.reference),
            Address(self.residual),
            Unsigned(ROWS as u32),
            Unsigned(SPARSE as u32),
            Unsigned(worlds()),
        ];
        let force = vec![
            Address(self.residual),
            Address(self.rows.diagonal),
            Address(self.rows.friction),
            Address(routing.counts.equalities),
            Address(routing.counts.frictions),
            Address(active),
            Address(self.row_force),
            Address(self.row_state),
            Unsigned(ROWS as u32),
            Unsigned(worlds()),
        ];
        Ok([acceleration, mass, residual, force])
    }
}

struct LiveSolver<'a> {
    actuation: Option<&'a actuation::Replay>,
    contacts: Option<&'a contact_rows::Replay<'a>>,
    search: Option<&'a search::Replay>,
    ray: Option<&'a ray::Replay>,
    line: Option<&'a line::Replay>,
    rows: Option<&'a row_update::Replay>,
    gradient_update: Option<&'a gradient_update::Replay>,
    next_search: Option<&'a search::NextReplay>,
    convergence: Option<&'a convergence::Replay>,
}

impl<'a> LiveSolver<'a> {
    fn new(
        actuation: Option<&'a actuation::Replay>,
        contacts: Option<&'a contact_rows::Replay<'a>>,
        search: Option<&'a search::Replay>,
        ray: Option<&'a ray::Replay>,
        line: Option<&'a line::Replay>,
        post_line: &'a PostLine,
    ) -> Self {
        Self {
            actuation,
            contacts,
            search,
            ray,
            line,
            rows: post_line.rows.as_ref(),
            gradient_update: post_line.gradient.as_ref(),
            next_search: post_line.search.as_ref(),
            convergence: post_line.convergence.as_ref(),
        }
    }

    fn compare_start(
        &self,
        source: &Source<'_>,
        routing: &Routing,
        state: &State,
        gradient: Option<&gradient::Replay>,
        hessian: Option<&hessian::Replay>,
    ) -> Result<usize> {
        let mut compared = 0;
        if let Some(actuation) = self.actuation {
            compared += actuation.compare(source)?;
        }
        if let Some(contacts) = self.contacts {
            compared += contacts.compare(source, &state.rows)?;
        }
        compared += compare_initial(source, routing, state)?;
        if source.root.join("warp_initial_rows.cubin").is_file() {
            compared += setup::compare_products(
                source,
                routing,
                state,
                self.ray.ok_or("missing initial sparse products")?,
                self.rows.ok_or("missing initial row kernel")?,
            )?;
        }
        if let Some(gradient) = gradient {
            compared += gradient.compare(source, routing)?;
        }
        if let Some(hessian) = hessian {
            compared += hessian.compare(source, routing)?;
        }
        if let Some(search) = self.search {
            compared += search.compare(source, routing)?;
        }
        Ok(compared)
    }

    fn compare_incremental(
        &self,
        source: &Source<'_>,
        routing: &Routing,
        module: CUmodule,
        hessian: &mut hessian::incremental::Replay,
        state: &State,
    ) -> Result<usize> {
        let initial = hessian.compare(source, routing)?;
        if !source.root.join("full_solver.bin").is_file() {
            return Ok(initial);
        }
        Ok(initial
            + self
                .iteration(module)?
                .verify(source, routing, hessian, state)?)
    }

    fn iteration(&self, module: CUmodule) -> Result<iteration::Inputs<'a>> {
        Ok(iteration::Inputs {
            init: module,
            ray: self
                .ray
                .ok_or("Newton loop requires resident ray products")?,
            line: self
                .line
                .ok_or("Newton loop requires a resident line search")?,
            rows: self.rows.ok_or("Newton loop requires resident rows")?,
            gradient: self
                .gradient_update
                .ok_or("Newton loop requires a resident gradient")?,
            search: self
                .next_search
                .ok_or("Newton loop requires a resident search")?,
            convergence: self
                .convergence
                .ok_or("Newton loop requires resident convergence")?,
        })
    }

    fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        let mut compared = 0;
        if let Some(ray) = self.ray {
            compared += ray.compare(source, routing)?;
        }
        if let Some(line) = self.line {
            compared += line.compare(source, routing)?;
        }
        if let Some(rows) = self.rows {
            compared += rows.compare(source, routing)?;
        }
        if let Some(gradient) = self.gradient_update {
            compared += gradient.compare(source, routing)?;
        }
        if let Some(next) = self.next_search {
            compared += next.compare(source, routing)?;
            if let Some(initial) = self.search {
                compared += initial.compare_cached(source)?;
            }
        }
        if let Some(convergence) = self.convergence {
            compared += convergence.compare(source)?;
        }
        Ok(compared)
    }
}

fn verify_replay(
    source: &Source<'_>,
    module: CUmodule,
    routing: &Routing,
    state: &State,
    live: &LiveSolver<'_>,
    stages: (Option<&gradient::Replay>, Option<&hessian::Replay>),
    incremental: Option<&mut hessian::incremental::Replay>,
) -> Result<()> {
    let (gradient, hessian) = stages;
    let mut compared = live.compare_start(source, routing, state, gradient, hessian)?;
    compared += live.compare(source, routing)?;
    if let Some(incremental) = incremental {
        compared += live.compare_incremental(source, routing, module, incremental, state)?;
    }
    println!(
        "Native Newton initialization: {compared} bitwise values across {} captured systems",
        worlds()
    );
    Ok(())
}

// Keep the setup sections available for both the isolated initialization
// check and the single physics graph containing the conditional solver.
struct Initialization<'a> {
    before: Vec<Vec<CudaGraphStage<'a>>>,
    update: Option<[CudaGraphStage<'a>; 1]>,
    forces: Vec<CudaGraphStage<'a>>,
}

impl<'a> Initialization<'a> {
    fn new(live: &LiveSolver<'a>) -> Self {
        let [frames, centers, velocity, forces] = live
            .actuation
            .map(actuation::Replay::stages)
            .unwrap_or_default();
        let collision = live
            .actuation
            .and_then(actuation::Replay::collision)
            .filter(|_| live.contacts.is_some());
        let mut before = vec![frames];
        if let Some(geometry) = collision {
            before.push(vec![geometry.frame()]);
            if let Some(sites) = geometry.sites() {
                before.push(vec![sites]);
            }
        }
        before.push(centers);
        if let Some(geometry) = collision {
            if let Some(lights) = geometry.lights() {
                before.push(vec![lights]);
            }
            before.push(geometry.stages());
        }
        // The connect rows need body velocities. Composite inertia and
        // actuator forces follow constraint construction in the stock step.
        before.push(velocity);
        if let Some(contacts) = live.contacts {
            before.extend([
                contacts.prefix(),
                contacts.allocation(),
                contacts.reset().into(),
                contacts.produce().into(),
            ]);
        }
        Self {
            before,
            update: live.contacts.map(contact_rows::Replay::update),
            forces,
        }
    }

    fn before_solver(&self) -> Vec<CudaGraphSection<'_>> {
        use CudaGraphSection::{Capture, Stages};
        let mut sections: Vec<_> = self.before.iter().map(|nodes| Stages(nodes)).collect();
        if let Some(update) = &self.update {
            sections.push(Capture);
            sections.push(Stages(update));
        }
        sections.push(Stages(&self.forces));
        sections
    }

    fn graph<'d>(
        &self,
        source: &Source<'d>,
        live: &LiveSolver<'_>,
        diagnostic: &[CudaGraphStage<'_>],
    ) -> Result<CudaGraph<'d>> {
        let mut sections = self.before_solver();
        sections.push(CudaGraphSection::Stages(diagnostic));
        // The contact scatter libraries and stage arguments outlive graph execution.
        unsafe {
            source
                .device
                .build_graph_with_capture(&sections, |_, stream| {
                    live.contacts
                        .ok_or("missing contact scatter")?
                        .publish(source, stream)
                })
        }
    }
}

fn prepare_initial_stages<'a>(
    source: &Source<'_>,
    module: CUmodule,
    args: &'a [Vec<Arg>; 4],
    gradient: Option<&'a gradient::Replay>,
    hessian: Option<&'a hessian::Replay>,
    live: &LiveSolver<'a>,
) -> Result<Vec<CudaGraphStage<'a>>> {
    let names = [
        "sonic_newton_acceleration",
        "sonic_newton_mass_acceleration",
        "sonic_newton_jacobian_residual",
        "sonic_newton_initial_row_force",
    ];
    const PARENTS: [&[usize]; 4] = [&[], &[0], &[0], &[2]];
    let mut stages = Vec::with_capacity(4);
    for (i, (name, cells)) in names.into_iter().zip([DOFS, DOFS, ROWS, ROWS]).enumerate() {
        stages.push(CudaKernelStage {
            function: source.device.get_function(module, name)?,
            grid: [(worlds() * cells as u32).div_ceil(BLOCK), 1, 1],
            block: [BLOCK, 1, 1],
            shared_bytes: 0,
            arguments: &args[i],
            predecessors: PARENTS[i],
        });
    }
    if let Some(gradient) = gradient {
        stages.extend(gradient.stages(source, module)?);
    }
    if let Some(hessian) = &hessian {
        let seed = stages.len();
        stages.extend(hessian.stages(source)?);
        if hessian.scatter.is_atomic() {
            // The deterministic producer writes separate records. An atomic
            // producer updates the seed in place and must wait for its stores.
            if seed != 6 || stages.len() != 8 {
                return Err("unexpected atomic Hessian seed and producer graph".into());
            }
            stages[seed + 1].predecessors = &[6];
        }
    }
    if let (None, Some(search)) = (&hessian, live.search) {
        stages.extend(search.clock_stages(source)?);
    }
    // These graphs borrow their arguments and buffers through synchronization.
    Ok(stages.into_iter().map(CudaGraphStage::Kernel).collect())
}

fn launch(
    source: &Source<'_>,
    module: CUmodule,
    graph: &CudaGraph<'_>,
    gradient: Option<&gradient::Replay>,
    hessian: Option<&hessian::Replay>,
    live: &LiveSolver<'_>,
    incremental: Option<&mut hessian::incremental::Replay>,
) -> Result<()> {
    unsafe { graph.enqueue(CUstream::null()) }?;
    if let Some(gradient) = gradient {
        gradient.publish(source)?;
    }
    let live_search = if let (Some(hessian), Some(search)) = (hessian, live.search) {
        hessian.publish(source.device)?;
        let cooperative = search.cooperative_stage();
        let mut stages = match cooperative {
            // Downstream diagnostics address four clock slots. These placeholders are
            // discarded before replace_initial maps the dependencies onto one launch.
            Some(entry) => vec![entry; search::CLOCK_NODES],
            None => search.clock_stages(source)?,
        };
        if let Some(ray) = live.ray {
            stages.extend(ray.stages(source)?);
        }
        let mut stages: Vec<_> = stages.into_iter().map(CudaGraphStage::Kernel).collect();
        if let Some(line) = live.line {
            line.extend_graph(source, &mut stages)?;
        }
        if let Some(rows) = live.rows {
            rows.extend_graph(source, &mut stages)?;
        }
        if let Some(gradient) = live.gradient_update {
            gradient.extend_graph(source, module, &mut stages)?;
        }
        if let Some(incremental) = incremental.as_deref() {
            incremental.extend_graph(source, &mut stages)?;
        }
        let build = |stages: &[CudaGraphStage<'_>]| -> Result<_> {
            if let Some(entry) = cooperative {
                cooperative_search::replace_initial(
                    source,
                    entry,
                    &stages[search::CLOCK_NODES..],
                    search::CLOCK_NODES,
                )
            } else {
                Ok(unsafe { source.device.build_graph(stages) }?)
            }
        };
        Some(if let Some(rows) = live.rows {
            rows.with_passes(source, &stages, 13, build)?
        } else {
            build(&stages)?
        })
    } else {
        None
    };
    if let Some(search_graph) = &live_search {
        unsafe { search_graph.enqueue(CUstream::null()) }?;
    }
    if let Some(gradient) = live.gradient_update {
        gradient.publish_first(source)?;
    }
    if let Some(incremental) = incremental {
        incremental.publish(source)?;
    }
    if let Some(next) = live.next_search {
        next.run(source)?;
    } else {
        source.device.synchronize()?;
    }
    if let Some(convergence) = live.convergence {
        convergence.run(source)?;
    }
    Ok(())
}

fn compare(
    source: &Source<'_>,
    name: &str,
    address: CUdeviceptr,
    width: usize,
    active: impl Fn(usize) -> usize,
) -> Result<usize> {
    compare_cells(source, name, address, width, |world, cell| {
        cell < active(world)
    })
}

fn compare_cells(
    source: &Source<'_>,
    name: &str,
    address: CUdeviceptr,
    width: usize,
    is_live: impl Fn(usize, usize) -> bool,
) -> Result<usize> {
    let count = world_count() * width;
    let expected = source.words::<4>(name, count)?;
    let mut actual = vec![0; count * 4];
    source.device.copy_bytes_d2h(&mut actual, address)?;
    let mut compared = 0;
    for (i, (actual, expected)) in actual.as_chunks::<4>().0.iter().zip(expected).enumerate() {
        let world = i / width;
        let live = is_live(world, i % width);
        let expected = if live {
            expected
        } else {
            UNWRITTEN.to_le_bytes()
        };
        if *actual != expected {
            return Err(format!(
                "{name}, sample {world}, cell {}: expected {:08x}, got {:08x}",
                i % width,
                u32::from_le_bytes(expected),
                u32::from_le_bytes(*actual)
            )
            .into());
        }
        compared += usize::from(live);
    }
    println!("{name}: {compared} active values matched bitwise");
    Ok(compared)
}

struct InitialReplays {
    gradient: Option<gradient::Replay>,
    hessian: Option<hessian::Replay>,
    search: Option<search::Replay>,
}

fn prepare_initial(
    source: &Source<'_>,
    routing: &Routing,
    sparse: &SparseBuffers,
    state: &State,
    args: &mut impl Iterator<Item = OsString>,
) -> Result<InitialReplays> {
    let mut gradient = gradient::Replay::prepare(source, routing, sparse, state)?;
    let Some(first) = args.next() else {
        if source.standalone {
            return Err("missing cooperative search for standalone rollout".into());
        }
        return Ok(InitialReplays {
            gradient,
            hessian: None,
            search: None,
        });
    };
    let initial = gradient
        .as_mut()
        .ok_or("Newton search needs the resident gradient")?;
    let build = search::Build::parse(first, args, source.standalone)?;
    let hessian = args
        .next()
        .map(|cubin| {
            let artifacts = hessian::Artifacts::parse(cubin, args)?;
            hessian::Replay::prepare(source, &artifacts, routing, sparse, state, &initial.groups)
        })
        .transpose()?;
    if let Some(hessian) = &hessian {
        initial.enable_scatter(source, routing, hessian.scatter_artifacts(), state, sparse)?;
    }
    let search = search::Replay::prepare(
        source,
        build,
        initial.gradient,
        hessian.as_ref().map(|hessian| hessian.matrix),
        sparse.active,
    )?;
    Ok(InitialReplays {
        gradient,
        hessian,
        search: Some(search),
    })
}

fn compare_initial(source: &Source<'_>, routing: &Routing, state: &State) -> Result<usize> {
    let live_rows = |world| routing.rows(world);
    let mut compared = compare(
        source,
        "Ma_initial_vector",
        state.acceleration,
        DOFS,
        |_| DOFS,
    )?;
    compared += compare(
        source,
        "Ma_initial",
        state.mass_acceleration,
        DOFS,
        |world| DOFS * usize::from(live_rows(world) > 0),
    )?;
    compared += compare(source, "Jaref_initial", state.residual, ROWS, live_rows)?;
    if source.root.join("initial_force.bin").is_file() {
        compared += compare(source, "initial_force", state.row_force, ROWS, live_rows)?;
        compared += compare(source, "initial_state", state.row_state, ROWS, live_rows)?;
    }
    Ok(compared)
}

fn prepare_ray(
    source: &Source<'_>,
    routing: &Routing,
    sparse: &SparseBuffers,
    mass_matrix: CUdeviceptr,
    search: Option<&search::Replay>,
    hessian: Option<&hessian::Replay>,
    args: &mut impl Iterator<Item = OsString>,
) -> Result<Option<ray::Replay>> {
    let Some(artifact) = args.next() else {
        return Ok(None);
    };
    let search = search.ok_or("Newton ray needs a resident search")?;
    if hessian.is_none() {
        return Err("Newton ray needs a resident Hessian".into());
    }
    Ok(Some(ray::Replay::prepare(
        source,
        routing,
        sparse,
        mass_matrix,
        search.direction(),
        Path::new(&artifact),
        args,
    )?))
}

fn prepare_line(
    source: &Source<'_>,
    routing: &Routing,
    state: &State,
    active: CUdeviceptr,
    search: Option<&search::Replay>,
    ray: Option<&mut ray::Replay>,
    args: &mut impl Iterator<Item = OsString>,
) -> Result<Option<line::Replay>> {
    let Some(artifact) = args.next() else {
        return Ok(None);
    };
    let ray = ray.ok_or("line search needs both resident ray products")?;
    let inertia_scale = ray.prepare_scale(source)?;
    let search = search.ok_or("line search needs the resident search")?;
    let inputs = line::Inputs {
        routing,
        state,
        search,
        ray,
        inertia_scale,
        active,
    };
    Ok(Some(line::Replay::prepare(
        source,
        inputs,
        Path::new(&artifact),
        args,
    )?))
}

struct PostLineInputs<'a> {
    routing: &'a Routing,
    state: &'a State,
    active: CUdeviceptr,
    initial: Option<&'a gradient::Replay>,
    search: Option<&'a search::Replay>,
    line: Option<&'a line::Replay>,
    hessian: Option<&'a hessian::Replay>,
}

#[derive(Default)]
struct PostLine {
    rows: Option<row_update::Replay>,
    gradient: Option<gradient_update::Replay>,
    hessian: Option<hessian::incremental::Replay>,
    search: Option<search::NextReplay>,
    convergence: Option<convergence::Replay>,
}

fn prepare_rows(
    source: &Source<'_>,
    inputs: &PostLineInputs<'_>,
    line: &line::Replay,
    artifact: OsString,
    args: &mut impl Iterator<Item = OsString>,
) -> Result<row_update::Replay> {
    let (artifact, counter) = if artifact == "--ordered-rows" {
        let counter = args.next().ok_or("missing row counter directory")?;
        (
            args.next().ok_or("missing ordered row kernel")?,
            Some(counter),
        )
    } else {
        (artifact, None)
    };
    let ordered = match &counter {
        Some(path) => {
            let hessian = inputs
                .hessian
                .ok_or("ordered rows require a resident Hessian")?;
            Some((hessian.scatter_artifacts()[0], Path::new(path)))
        }
        None => None,
    };
    row_update::Replay::prepare(
        source,
        inputs.routing,
        inputs.state,
        inputs.active,
        line,
        row_update::Deployment {
            artifact: Path::new(&artifact),
            ordered,
        },
        args,
    )
}

fn prepare_post_line(
    source: &Source<'_>,
    inputs: PostLineInputs<'_>,
    args: &mut impl Iterator<Item = OsString>,
) -> Result<PostLine> {
    let Some(artifact) = args.next() else {
        return Ok(PostLine::default());
    };
    let line = inputs
        .line
        .ok_or("tracked rows need the resident line search")?;
    let rows = prepare_rows(source, &inputs, line, artifact, args)?;
    let gradient = args
        .next()
        .map(|artifact| {
            let inputs = gradient_update::Inputs {
                routing: inputs.routing,
                initial: inputs
                    .initial
                    .ok_or("post-line update needs the initial gradient")?,
                search: inputs
                    .search
                    .ok_or("post-line update needs the initial search")?,
                line,
                rows: &rows,
                scatter_artifacts: inputs.hessian.map(hessian::Replay::scatter_artifacts),
            };
            gradient_update::Replay::prepare(source, inputs, Path::new(&artifact))
        })
        .transpose()?;
    let hessian = match args.next() {
        None => None,
        Some(flag) if flag == "--incremental-hessian" && gradient.is_some() => {
            let hessian = inputs
                .hessian
                .ok_or("incremental Hessian requires an initial matrix")?;
            Some(hessian::incremental::Replay::prepare(
                source,
                inputs.routing,
                hessian,
                &rows,
            )?)
        }
        Some(_) => return Err("unexpected incremental Hessian replay argument".into()),
    };
    let search = match args.next() {
        None => None,
        Some(flag) if flag == "--second-search" => {
            let hessian = hessian
                .as_ref()
                .ok_or("second search needs the incremental Hessian")?;
            let search = inputs
                .search
                .ok_or("second search needs the preceding search")?;
            let gradient = gradient
                .as_ref()
                .ok_or("second search needs the updated gradient")?;
            Some(search::NextReplay::prepare(
                source,
                search,
                gradient,
                hessian.search_inputs(),
            )?)
        }
        Some(_) => return Err("unexpected second search replay argument".into()),
    };
    let convergence = args
        .next()
        .map(|artifact| {
            let inputs = convergence::Inputs {
                routing: inputs.routing,
                active: inputs.active,
                smooth_force: inputs.state.smooth_force,
                line,
                gradient: gradient
                    .as_ref()
                    .ok_or("convergence requires the updated gradient")?,
                search: search
                    .as_ref()
                    .ok_or("convergence requires the second search")?,
            };
            convergence::Replay::prepare(source, inputs, Path::new(&artifact), args)
        })
        .transpose()?;
    Ok(PostLine {
        rows: Some(rows),
        gradient,
        hessian,
        search,
        convergence,
    })
}

fn main() -> Result<()> {
    let trace = resident_limits::args()
        .nth(1)
        .ok_or("missing Newton initialization trace")?;
    let trace = Path::new(&trace);
    let horizon = trace.join("rollout_decisions.bin");
    let options = resident_limits::config();
    let mjlab = !options.mjlab_update.is_empty();
    if options
        .mjlab_live_worlds
        .is_some_and(|count| count != worlds())
    {
        return Err("live MJLab training must use the physics world count".into());
    }
    if let Some(count) = options.mjlab_live_worlds {
        println!("Live training with {count} worlds from a shared initial pose");
    }
    if mjlab
        && (!horizon.try_exists()?
            || !trace.join("standalone_rollout").is_file()
            || !trace.join("policy_signals.cubin").is_file()
            || (options.mjlab_live_worlds.is_none() && !(4..=32).contains(&world_count())))
    {
        return Err(
            "MJLab requires a standalone SONIC task with 4–32 captured worlds or live timing"
                .into(),
        );
    }
    if horizon.try_exists()? && !mjlab {
        if !trace.join("standalone_rollout").is_file()
            || !trace.join("batch_ctrl.bin").is_file()
            || !trace.join("policy_actor.cubin").is_file()
        {
            return Err("an extended horizon requires a standalone policy batch".into());
        }
        let word = std::fs::read(&horizon)?
            .try_into()
            .map_err(|_| "invalid rollout decision count")?;
        learner::set_decisions(u32::from_le_bytes(word) as usize)?;
    }
    if mjlab {
        if fs::read(horizon)? != 24u32.to_le_bytes() {
            return Err("MJLab requires 24 decisions".into());
        }
        learner::set_decisions(24)?;
    }
    if !mjlab
        && world_count() != rollout::STEPS
        && !(trace.join("standalone_rollout").is_file() && trace.join("batch_ctrl.bin").is_file())
    {
        return Err("custom world counts require a standalone batch trace".into());
    }
    let capacities = scatter_capacity::Capacities::read(trace)?;
    if !trace.join("fit_scatter").is_file() {
        return capacities.run(|limits| replay(limits, false));
    }
    if resident_limits::config().calibrate_scatter {
        return replay(capacities, true);
    }
    capacities.run_fitted(trace, |limits| replay(limits, false))
}

fn replay(capacities: scatter_capacity::Capacities, calibrate: bool) -> Result<()> {
    let mut args = resident_limits::args();
    let cubin = args.next().ok_or("missing Newton initialization cubin")?;
    let trace = args.next().ok_or("missing Newton initialization trace")?;
    let device = resident_limits::driver()?;
    let source = Source::new(Path::new(&trace), &device, capacities, calibrate)?;
    if !source.standalone && source.root.join("warp_solver.cubin").is_file() {
        setup::compare(&source)?;
    }
    let module = device.load_cubin(Path::new(&cubin))?;
    let routing = Routing::read(&source)?;
    let contacts = contact_rows::Layout::read(&source, &routing)?;
    let state = State::allocate(&source, contacts.as_ref())?;
    let sparse = SparseBuffers::upload(&source, &routing, contacts.as_ref())?;
    let Solver {
        initial:
            InitialReplays {
                gradient,
                hessian,
                search,
            },
        ray,
        line,
        mut post_line,
    } = prepare_solver(&source, &routing, &sparse, &state, &mut args)?;
    let actuation = actuation::Replay::prepare(&source, &state)?;
    let contact_rows = contact_rows::Replay::prepare(
        &source,
        &routing,
        &state,
        &sparse,
        contacts.as_ref(),
        hessian.as_ref().map(hessian::Replay::scatter_artifacts),
        contact_rows::Sources {
            frames: actuation.as_ref().and_then(actuation::Replay::frames),
            geometry: actuation
                .as_ref()
                .and_then(actuation::Replay::collision)
                .map(collision::Replay::contacts),
        },
    )?;
    let mut incremental = post_line.hessian.take();
    let live = LiveSolver::new(
        actuation.as_ref(),
        contact_rows.as_ref(),
        search.as_ref(),
        ray.as_ref(),
        line.as_ref(),
        &post_line,
    );
    let setup = Initialization::new(&live);
    if !source.standalone {
        let args = state.arguments(&source, &routing, &sparse)?;
        let diagnostic = prepare_initial_stages(
            &source,
            module,
            &args,
            gradient.as_ref(),
            hessian.as_ref(),
            &live,
        )?;
        let initial = setup.graph(&source, &live, &diagnostic)?;
        launch(
            &source,
            module,
            &initial,
            gradient.as_ref(),
            hessian.as_ref(),
            &live,
            incremental.as_mut(),
        )?;
        verify_replay(
            &source,
            module,
            &routing,
            &state,
            &live,
            (gradient.as_ref(), hessian.as_ref()),
            incremental.as_mut(),
        )?;
    }
    if source.standalone || source.root.join("native_rollout").is_file() {
        let step = rollout::Step::new(
            &live,
            module,
            &state,
            &setup,
            gradient.as_ref(),
            hessian.as_ref(),
            incremental.as_mut(),
        )?;
        step.verify(&source, &routing, &sparse)?;
    }
    source.save_peaks()
}

struct Solver {
    initial: InitialReplays,
    ray: Option<ray::Replay>,
    line: Option<line::Replay>,
    post_line: PostLine,
}

fn prepare_solver(
    source: &Source<'_>,
    routing: &Routing,
    sparse: &SparseBuffers,
    state: &State,
    args: &mut impl Iterator<Item = OsString>,
) -> Result<Solver> {
    let InitialReplays {
        gradient,
        hessian,
        search,
    } = prepare_initial(source, routing, sparse, state, args)?;
    let mut ray = prepare_ray(
        source,
        routing,
        sparse,
        state.mass_matrix,
        search.as_ref(),
        hessian.as_ref(),
        args,
    )?;
    let line = prepare_line(
        source,
        routing,
        state,
        sparse.active_word,
        search.as_ref(),
        ray.as_mut(),
        args,
    )?;
    let post_line = prepare_post_line(
        source,
        PostLineInputs {
            routing,
            state,
            active: sparse.active_word,
            initial: gradient.as_ref(),
            search: search.as_ref(),
            line: line.as_ref(),
            hessian: hessian.as_ref(),
        },
        args,
    )?;
    if args.next().is_some() {
        return Err("unexpected Newton replay argument".into());
    }
    Ok(Solver {
        initial: InitialReplays {
            gradient,
            hessian,
            search,
        },
        ray,
        line,
        post_line,
    })
}
