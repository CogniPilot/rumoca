//! Bind the Modelica blocked Newton clock to the resident initialization graph.

use super::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, DOFS, Result,
    Routing, Source, UNWRITTEN, WORLDS, compare, compare_cells, cooperative_search, gradient_update,
};
use std::{ffi::OsString, path::Path};

use super::hessian::{MATRIX, PADDED};

const GRADIENT_STAGE: usize = 5;
const ISOLATED_START: usize = 7;
const FIELDS: [&str; 4] = [
    "initial_hfactor",
    "initial_search",
    "initial_search_dot",
    "initial_newton_decrement",
];
const WIDTHS: [usize; 4] = [MATRIX, DOFS, 1, 1];
const NEXT_FIELDS: [&str; 4] = [
    "post_line_solved_hfactor",
    "post_line_solved_search",
    "post_line_solved_search_dot",
    "post_line_solved_newton_decrement",
];
const CACHED_FIELDS: [&str; 4] = [
    "cached_factor_factor",
    "cached_factor_search",
    "cached_factor_search_dot",
    "cached_factor_newton_decrement",
];

pub(super) struct Replay {
    module: CUmodule,
    arguments: [Vec<Arg>; 4],
    resident_hessian: bool,
    status: CUdeviceptr,
    pub(super) outputs: [CUdeviceptr; 4],
    y: CUdeviceptr,
    p: CUdeviceptr,
    layout: Layout,
    cooperative: Option<cooperative_search::Initial>,
}

pub(super) struct NextReplay {
    module: CUmodule,
    initial: [CUdeviceptr; 4],
    pub(super) outputs: [CUdeviceptr; 4],
    status: CUdeviceptr,
    arguments: [Vec<Arg>; 3],
    cooperative: Option<cooperative_search::Stable>,
}

pub(super) struct Layout {
    y: u32,
    p: u32,
    workspace: u32,
}

impl Layout {
    pub(super) fn parse(args: &mut impl Iterator<Item = OsString>) -> Result<Self> {
        let mut field = || -> Result<u32> {
            let word = args.next().ok_or("missing Newton search layout field")?;
            Ok(word
                .to_str()
                .ok_or("invalid Newton search layout field")?
                .parse()?)
        };
        let y = field()?;
        let p = field()?;
        let workspace = field()?;
        if y == 0 || p == 0 {
            return Err("empty Newton search lane buffer".into());
        }
        Ok(Self { y, p, workspace })
    }
}

impl Replay {
    pub(super) fn direction(&self) -> CUdeviceptr {
        self.outputs[1]
    }

    pub(super) fn squared_direction(&self) -> CUdeviceptr {
        self.outputs[2]
    }

    pub(super) fn decrement(&self) -> CUdeviceptr {
        self.outputs[3]
    }

    pub(super) fn prepare(
        source: &Source<'_>,
        cubin: &Path,
        layout: Layout,
        gradient: CUdeviceptr,
        hessian: Option<CUdeviceptr>,
        active: CUdeviceptr,
    ) -> Result<Self> {
        use Arg::{Address, Float64, Unsigned};
        let module = source.device.load_cubin(cubin)?;
        let outputs = search_outputs(source)?;
        let cooperative = hessian
            .map(|hessian| {
                cooperative_search::Initial::prepare(
                    source,
                    cooperative_search::Inputs { hessian, gradient },
                    outputs,
                )
            })
            .transpose()?
            .flatten();
        if cooperative.is_none() {
            attach_workspace(source, module, layout.workspace)?;
        }
        let worlds = WORLDS as usize;
        let y = source
            .device
            .alloc_bytes(worlds * layout.y as usize * size_of::<f64>())?;
        let p = source
            .device
            .alloc_bytes(worlds * layout.p as usize * size_of::<f64>())?;
        let status = source.upload(&vec![(-1_i32).to_le_bytes(); worlds], 0)?;
        let starts = vec![
            Address(y),
            Address(p),
            Unsigned(layout.y),
            Unsigned(layout.p),
            Unsigned(WORLDS),
        ];
        let pack = vec![
            hessian
                .map(Address)
                .map_or_else(|| source.field::<4>("initial_h", worlds * MATRIX), Ok)?,
            Address(gradient),
            Address(active),
            Address(p),
            Unsigned(WORLDS),
        ];
        let mut tick = vec![Float64(0.0), Address(y), Address(p), Address(status)];
        tick.extend([Unsigned(layout.y), Unsigned(layout.p), Unsigned(WORLDS)]);
        let mut publish = vec![Address(p), Address(status), Address(active)];
        publish.extend(outputs.map(Address));
        publish.push(Unsigned(WORLDS));
        Ok(Self {
            module,
            arguments: [starts, pack, tick, publish],
            resident_hessian: hessian.is_some(),
            status,
            outputs,
            y,
            p,
            layout,
            cooperative,
        })
    }

    pub(super) fn cooperative_stage(&self) -> Option<CudaKernelStage<'_>> {
        self.cooperative
            .as_ref()
            .map(cooperative_search::Initial::stage)
    }

    pub(super) fn stages(&self, source: &Source<'_>) -> Result<Vec<CudaKernelStage<'_>>> {
        let dependencies = if self.resident_hessian {
            // Resident scatter publishes on the same stream before this graph.
            [&[0][..], &[1][..], &[2][..]]
        } else {
            [
                &[ISOLATED_START, GRADIENT_STAGE][..],
                &[ISOLATED_START + 1][..],
                &[ISOLATED_START + 2][..],
            ]
        };
        let nodes = [
            ("Agibot089BlockedNewton_load_starts_batch", 1, &[][..]),
            ("sonic_newton_search_pack", MATRIX, dependencies[0]),
            (
                "Agibot089BlockedNewton_clock_tick_batch",
                1,
                dependencies[1],
            ),
            ("sonic_newton_search_publish", MATRIX, dependencies[2]),
        ];
        self.arguments
            .iter()
            .zip(nodes)
            .map(|(arguments, (entry, cells, predecessors))| {
                let block = if cells == 1 { 32 } else { BLOCK };
                Ok(CudaKernelStage {
                    function: source.device.get_function(self.module, entry)?,
                    grid: [(WORLDS * cells as u32).div_ceil(block), 1, 1],
                    block: [block, 1, 1],
                    shared_bytes: 0,
                    arguments,
                    predecessors,
                })
            })
            .collect()
    }

    pub(super) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        if let Some(cooperative) = &self.cooperative {
            cooperative.compare_deployment(source)?;
        } else {
            self.check_clock(source)?;
        }
        compare_outputs(
            source,
            |world| routing.rows(world) > 0,
            FIELDS,
            self.outputs,
        )
    }

    fn check_clock(&self, source: &Source<'_>) -> Result<()> {
        let mut status = vec![0; WORLDS as usize * size_of::<i32>()];
        source.device.copy_bytes_d2h(&mut status, self.status)?;
        for (world, &word) in status.as_chunks::<4>().0.iter().enumerate() {
            if i32::from_le_bytes(word) < 0 {
                return Err(format!("Modelica Newton search failed at sample {world}").into());
            }
        }
        Ok(())
    }

    pub(super) fn compare_cached(&self, source: &Source<'_>) -> Result<usize> {
        if !source.root.join("cached_factor_count.bin").is_file() {
            return Ok(0);
        }
        let worlds = WORLDS as usize;
        let cases = usize::try_from(i64::from_le_bytes(
            source.words("cached_factor_count", 1)?[0],
        ))?;
        if cases == 0 || cases > worlds {
            return Err("invalid cached-factor witness count".into());
        }
        let mut factor = source.words::<4>(CACHED_FIELDS[0], worlds * MATRIX)?;
        for (index, value) in factor.iter_mut().enumerate() {
            let cell = index % MATRIX;
            if index / MATRIX >= cases || cell / PADDED > cell % PADDED {
                *value = UNWRITTEN.to_le_bytes();
            }
        }
        let factor = source.upload(&factor, 0)?;
        let gradient =
            source.upload(&source.words::<4>("cached_factor_grad", worlds * DOFS)?, 0)?;
        let changes: Vec<_> = (0..worlds)
            .map(|world| i32::from(world < cases).to_le_bytes())
            .collect();
        let changed = source.upload(&changes, 0)?;
        let quadratic = source.upload(&[[0; 4]; WORLDS as usize], 0)?;
        let initial = [
            factor,
            source.output(worlds * DOFS)?,
            source.output(worlds)?,
            source.output(worlds)?,
        ];
        let inputs = cooperative_search::Inputs {
            hessian: factor,
            gradient,
        };
        let changes = cooperative_search::Changes {
            state: changed,
            quadratic,
        };
        let replay = NextReplay::bind(source, self, initial, inputs, changes)?;
        replay.run(source)?;
        let active = |world| world < cases;
        replay.check_clock(source, active)?;
        let total = compare_outputs(source, active, CACHED_FIELDS, replay.outputs)?;
        println!("Newton cached search: {total} bitwise values across {cases} captured systems");
        Ok(total)
    }
}

impl NextReplay {
    pub(super) fn live_direction(&self) -> [CUdeviceptr; 3] {
        [self.outputs[1], self.outputs[2], self.outputs[3]]
    }

    pub(super) fn iteration(
        &self,
        source: &Source<'_>,
        done: CUdeviceptr,
    ) -> Result<Vec<crate::iteration::Kernel>> {
        if let Some(cooperative) = &self.cooperative {
            return Ok(vec![cooperative.iteration(done)]);
        }
        let mut pack = self.arguments[0].clone();
        pack[1] = Arg::Address(self.outputs[0]);
        [
            (
                "sonic_newton_search_next_pack",
                MATRIX as u32,
                BLOCK,
                pack,
                &[][..],
            ),
            (
                "sonic_newton_search_next_tick",
                1,
                32,
                self.arguments[1].clone(),
                &[0][..],
            ),
            (
                "sonic_newton_search_next_publish",
                MATRIX as u32,
                BLOCK,
                self.arguments[2].clone(),
                &[1][..],
            ),
        ]
        .into_iter()
        .map(|(name, cells, block, arguments, predecessors)| {
            crate::iteration::Kernel::linear(
                source,
                self.module,
                name,
                cells,
                block,
                arguments,
                predecessors,
            )
        })
        .collect()
    }

    pub(super) fn decrement(&self) -> CUdeviceptr {
        self.outputs[3]
    }

    pub(super) fn prepare(
        source: &Source<'_>,
        search: &Replay,
        gradient_update: &gradient_update::Replay,
        [matrix, quadratic]: [CUdeviceptr; 2],
    ) -> Result<Self> {
        let [gradient, decrement, changed] = gradient_update.next_search_inputs();
        let [factor, direction, squared, _] = search.outputs;
        Self::bind(
            source,
            search,
            [factor, direction, squared, decrement],
            cooperative_search::Inputs {
                hessian: matrix,
                gradient,
            },
            cooperative_search::Changes {
                state: changed,
                quadratic,
            },
        )
    }

    fn bind(
        source: &Source<'_>,
        search: &Replay,
        initial: [CUdeviceptr; 4],
        inputs: cooperative_search::Inputs,
        changes: cooperative_search::Changes,
    ) -> Result<Self> {
        use Arg::{Address, Float64, Unsigned};
        let outputs = search_outputs(source)?;
        let status = source.upload(&[(-1_i32).to_le_bytes(); WORLDS as usize], 0)?;
        let pack = vec![
            Address(inputs.hessian),
            Address(initial[0]),
            Address(inputs.gradient),
            Address(changes.state),
            Address(changes.quadratic),
            Address(search.p),
            Unsigned(WORLDS),
        ];
        let tick = vec![
            Float64(0.0),
            Address(search.y),
            Address(search.p),
            Address(status),
            Unsigned(search.layout.y),
            Unsigned(search.layout.p),
            Address(changes.state),
            Unsigned(WORLDS),
        ];
        let mut publish = vec![Address(search.p), Address(status), Address(changes.state)];
        publish.extend(outputs.map(Address));
        publish.push(Unsigned(WORLDS));
        Ok(Self {
            module: search.module,
            initial,
            outputs,
            status,
            arguments: [pack, tick, publish],
            cooperative: search
                .cooperative
                .as_ref()
                .map(|entry| entry.stable(inputs, changes, outputs)),
        })
    }

    pub(super) fn run(&self, source: &Source<'_>) -> Result<()> {
        let mut stages = Vec::with_capacity(7);
        for (field, width) in WIDTHS.into_iter().enumerate() {
            stages.push(CudaGraphStage::Copy {
                source: self.initial[field],
                destination: self.outputs[field],
                bytes: WORLDS as usize * width * size_of::<f32>(),
                predecessors: &[],
            });
        }
        if let Some(cooperative) = &self.cooperative {
            stages.push(CudaGraphStage::Kernel(cooperative.stage()));
        } else {
            self.append_clock(source, &mut stages)?;
        }
        let graph = unsafe { source.device.build_graph(&stages) }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        source.device.synchronize()?;
        Ok(())
    }

    fn append_clock<'a>(
        &'a self,
        source: &Source<'_>,
        stages: &mut Vec<CudaGraphStage<'a>>,
    ) -> Result<()> {
        for (index, (entry, cells, block, predecessors)) in [
            (
                "sonic_newton_search_next_pack",
                MATRIX as u32,
                BLOCK,
                &[][..],
            ),
            ("sonic_newton_search_next_tick", 1, 32, &[4][..]),
            (
                "sonic_newton_search_next_publish",
                MATRIX as u32,
                BLOCK,
                &[0, 1, 2, 3, 5][..],
            ),
        ]
        .into_iter()
        .enumerate()
        {
            stages.push(CudaGraphStage::Kernel(CudaKernelStage {
                function: source.device.get_function(self.module, entry)?,
                grid: [(WORLDS * cells).div_ceil(block), 1, 1],
                block: [block, 1, 1],
                shared_bytes: 0,
                arguments: &self.arguments[index],
                predecessors,
            }));
        }
        Ok(())
    }

    pub(super) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        let count = WORLDS as usize;
        let changed = source.words::<4>("post_line_state_changed_count", count)?;
        let quadratic = source.words::<4>("post_line_quad_changed_count", count)?;
        let needed =
            |world: usize| routing.rows(world) > 0 && i32::from_le_bytes(changed[world]) > 0;
        self.check_clock(source, needed)?;
        let [mut retained, mut fresh, mut cached] = [0; 3];
        for (world, &quadratic) in quadratic.iter().enumerate() {
            if !needed(world) {
                retained += 1;
            } else if i32::from_le_bytes(quadratic) > 0 {
                fresh += 1;
            } else {
                cached += 1;
            }
        }
        let total = compare_outputs(
            source,
            |world| routing.rows(world) > 0,
            NEXT_FIELDS,
            self.outputs,
        )?;
        println!(
            "Newton second search: {total} bitwise values, {fresh} refactored, {cached} cached, {retained} retained"
        );
        Ok(total)
    }

    fn check_clock(&self, source: &Source<'_>, needed: impl Fn(usize) -> bool) -> Result<()> {
        if self.cooperative.is_some() {
            return Ok(());
        }
        let mut status = vec![0; WORLDS as usize * size_of::<i32>()];
        source.device.copy_bytes_d2h(&mut status, self.status)?;
        for (world, &word) in status.as_chunks::<4>().0.iter().enumerate() {
            let passes = i32::from_le_bytes(word);
            let needed = needed(world);
            if (needed && passes <= 0) || (!needed && passes != -1) {
                return Err(
                    format!("wrong second Newton clock state in world {world}: {passes}").into(),
                );
            }
        }
        Ok(())
    }
}

fn search_outputs(source: &Source<'_>) -> Result<[CUdeviceptr; 4]> {
    let worlds = WORLDS as usize;
    Ok([
        source.output(worlds * MATRIX)?,
        source.output(worlds * DOFS)?,
        source.output(worlds)?,
        source.output(worlds)?,
    ])
}

fn compare_outputs(
    source: &Source<'_>,
    is_active: impl Fn(usize) -> bool,
    fields: [&str; 4],
    outputs: [CUdeviceptr; 4],
) -> Result<usize> {
    let mut compared = compare_cells(source, fields[0], outputs[0], MATRIX, |world, cell| {
        is_active(world) && cell / PADDED <= cell % PADDED
    })?;
    for field in 1..fields.len() {
        let width = WIDTHS[field];
        compared += compare(source, fields[field], outputs[field], width, |world| {
            width * usize::from(is_active(world))
        })?;
    }
    Ok(compared)
}

fn attach_workspace(source: &Source<'_>, module: CUmodule, bytes: u32) -> Result<()> {
    if bytes == 0 {
        return Ok(());
    }
    let workspace = source
        .device
        .alloc_bytes(bytes as usize * WORLDS as usize)?;
    let arguments = [Arg::Address(workspace)];
    let stage = CudaKernelStage {
        function: source
            .device
            .get_function(module, "Agibot089BlockedNewton_typed_workspace_attach")?,
        grid: [1; 3],
        block: [1; 3],
        shared_bytes: 0,
        arguments: &arguments,
        predecessors: &[],
    };
    // Both modules and their buffers remain alive through the search replay.
    let graph = unsafe { source.device.build_kernel_graph(&[stage]) }?;
    unsafe { graph.enqueue(CUstream::null()) }?;
    source.device.synchronize()?;
    Ok(())
}
