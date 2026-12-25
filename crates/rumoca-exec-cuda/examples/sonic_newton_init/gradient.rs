//! Connect the deterministic generalized-force and gradient stages to row initialization.

use super::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaKernelStage, DOFS, ROWS, Result, Routing,
    SPARSE, Source, SparseBuffers, State, UNWRITTEN, WORLDS, compare, force_transpose,
    gradient_scatter,
};
use std::path::Path;

pub(super) struct Replay {
    force: CUdeviceptr,
    pub(super) gradient: CUdeviceptr,
    pub(super) groups: Groups,
    norm: CUdeviceptr,
    smooth: CUdeviceptr,
    arguments: [Vec<Arg>; 3],
    pub(super) scatter: Option<gradient_scatter::Replay>,
    pub(super) transpose: Option<force_transpose::Replay>,
}

pub(super) struct NextGradient {
    pub(super) row_force: CUdeviceptr,
    pub(super) mass_acceleration: CUdeviceptr,
    pub(super) changed: CUdeviceptr,
    pub(super) force: CUdeviceptr,
    pub(super) gradient: CUdeviceptr,
    pub(super) norm: CUdeviceptr,
}

pub(super) struct Groups {
    pub(super) heads: Vec<[u8; 8]>,
    pub(super) widths: Vec<[u8; 8]>,
    pub(super) counts: Vec<[u8; 8]>,
}

impl Groups {
    fn read(source: &Source<'_>, routing: &Routing) -> Result<Self> {
        let worlds = WORLDS as usize;
        let groups = Self {
            heads: source.witness("jtdaj_adr", worlds * ROWS)?,
            widths: source.witness("jtdaj_nrow", worlds * ROWS)?,
            counts: source.witness("jtdaj_nblock", worlds)?,
        };
        for world in 0..groups.counts.len() {
            groups.validate_groups(routing, world)?;
        }
        Ok(groups)
    }

    fn validate_groups(&self, routing: &Routing, world: usize) -> Result<()> {
        let count = usize::try_from(i64::from_le_bytes(self.counts[world]))?;
        if count > ROWS {
            return Err("Newton JTDAJ group count exceeds capacity".into());
        }
        for group in world * ROWS..world * ROWS + count {
            let head = usize::try_from(i64::from_le_bytes(self.heads[group]))?;
            let members = usize::try_from(i64::from_le_bytes(self.widths[group]))?;
            if members == 0
                || head
                    .checked_add(members)
                    .is_none_or(|end| end > routing.rows(world))
            {
                return Err("Newton JTDAJ group exceeds the active rows".into());
            }
            check_group_columns(routing, world, head, members)?;
        }
        Ok(())
    }
}

fn check_group_columns(routing: &Routing, world: usize, head: usize, members: usize) -> Result<()> {
    let head = world * ROWS + head;
    let base = world * SPARSE;
    let width = i64::from_le_bytes(routing.entries[head]) as usize;
    let first = i32::from_le_bytes(routing.row_starts[head]) as usize;
    let columns = &routing.columns[base + first..base + first + width];
    let mut occupied = [false; DOFS];
    for &column in columns {
        let axis = u64::from_le_bytes(column) as usize;
        if std::mem::replace(&mut occupied[axis], true) {
            return Err("Newton JTDAJ group contains a duplicate column".into());
        }
    }
    for member in 1..members {
        let row = head + member;
        let start = first + member * width;
        if i32::from_le_bytes(routing.row_starts[row]) as usize != start
            || i64::from_le_bytes(routing.entries[row]) as usize != width
            || &routing.columns[base + start..base + start + width] != columns
        {
            return Err("Newton JTDAJ group members must share contiguous column support".into());
        }
    }
    Ok(())
}

impl Replay {
    pub(super) fn smooth(&self) -> CUdeviceptr {
        self.smooth
    }

    pub(super) fn force_topology(&self) -> Option<force_transpose::Topology> {
        self.transpose
            .as_ref()
            .map(force_transpose::Replay::topology)
    }

    pub(super) fn enable_scatter(
        &mut self,
        source: &Source<'_>,
        routing: &Routing,
        paths: [&Path; 2],
        state: &State,
        sparse: &SparseBuffers,
    ) -> Result<()> {
        if !source.root.join("gradient_scatter.cubin").is_file() {
            return Ok(());
        }
        let changed = sparse.active_word;
        let done: Vec<_> = (0..WORLDS as usize)
            .map(|world| [u8::from(routing.initially_done(world))])
            .collect();
        let norm: Vec<_> = done
            .iter()
            .map(|&[done]| if done == 0 { 0_u32 } else { UNWRITTEN }.to_le_bytes())
            .collect();
        source
            .device
            .copy_bytes_h2d(self.norm, norm.as_flattened())?;
        let done = source.upload(&done, 0)?;
        self.scatter = Some(gradient_scatter::Replay::prepare(
            source,
            paths,
            gradient_scatter::Fields {
                smooth: self.smooth,
                constraint: self.force,
                mass: state.mass_acceleration,
                changed,
                done,
                gradient: self.gradient,
                norm: self.norm,
            },
            gradient_scatter::Pass::Initial,
        )?);
        if source.root.join("force_transpose.cubin").is_file() {
            self.transpose = Some(force_transpose::Replay::prepare(
                source,
                paths,
                force_transpose::Topology::prepare(routing, sparse)?,
                force_transpose::Fields {
                    row_force: state.row_force,
                    generalized: self.force,
                    changed,
                    done,
                },
            )?);
        }
        Ok(())
    }

    pub(super) fn publish(&self, source: &Source<'_>) -> Result<()> {
        if let (Some(transpose), Some(scatter)) = (&self.transpose, &self.scatter) {
            transpose.publish(source, CUstream::null())?;
            scatter.enqueue_producer(source)?;
        }
        if let Some(scatter) = &self.scatter {
            scatter.publish(source, CUstream::null())?;
        }
        Ok(())
    }

    pub(super) fn outputs(&self) -> [CUdeviceptr; 3] {
        [self.force, self.gradient, self.norm]
    }

    pub(super) fn iteration_arguments(&self, next: NextGradient) -> [Vec<Arg>; 3] {
        use Arg::{Address, Unsigned};
        let mut force = self.arguments[0].clone();
        force[1] = Address(next.row_force);
        force[9] = Address(next.changed);
        force[10] = Address(next.force);
        let gradient = vec![
            Address(next.mass_acceleration),
            Address(self.smooth),
            Address(next.force),
            Address(next.changed),
            Address(next.gradient),
            Unsigned(WORLDS),
        ];
        let norm = vec![
            Address(next.gradient),
            Address(next.changed),
            Address(next.norm),
            Unsigned(WORLDS),
        ];
        [force, gradient, norm]
    }

    pub(super) fn prepare(
        source: &Source<'_>,
        routing: &Routing,
        sparse: &SparseBuffers,
        state: &State,
    ) -> Result<Option<Self>> {
        use Arg::{Address, Unsigned};
        if !source.root.join("deterministic.bin").is_file() {
            return Ok(None);
        }
        if std::fs::read(source.root.join("deterministic.bin"))? != [1] {
            return Err("Newton gradient requires a deterministic reference".into());
        }
        let groups = Groups::read(source, routing)?;
        let buffers = sparse.groups()?;
        let cells = WORLDS as usize * DOFS;
        let force = source.output(cells)?;
        let gradient = source.output(cells)?;
        let norm = source.output(WORLDS as usize)?;
        let smooth = state.smooth_force;
        let force_args = vec![
            Address(sparse.jacobian),
            Address(state.row_force),
            Address(sparse.columns),
            Address(sparse.start_wide),
            Address(sparse.width),
            Address(buffers.heads.wide),
            Address(buffers.widths.wide),
            Address(buffers.counts.wide),
            Address(buffers.friction.wide),
            Address(sparse.active),
            Address(force),
            Unsigned(WORLDS),
        ];
        let gradient_args = vec![
            Address(state.mass_acceleration),
            Address(smooth),
            Address(force),
            Address(sparse.active),
            Address(gradient),
            Unsigned(WORLDS),
        ];
        let norm_args = vec![
            Address(gradient),
            Address(sparse.active),
            Address(norm),
            Unsigned(WORLDS),
        ];
        Ok(Some(Self {
            force,
            gradient,
            groups,
            norm,
            smooth,
            arguments: [force_args, gradient_args, norm_args],
            scatter: None,
            transpose: None,
        }))
    }

    pub(super) fn stages(
        &self,
        source: &Source<'_>,
        module: CUmodule,
    ) -> Result<Vec<CudaKernelStage<'_>>> {
        if let Some(transpose) = &self.transpose {
            return Ok(transpose.stages([&[3], &[4]]).into());
        }
        let count = if self.scatter.is_some() { 1 } else { 3 };
        let mut stages = self
            .arguments
            .iter()
            .take(count)
            .zip([
                ("sonic_newton_constraint_force", DOFS, &[3][..]),
                ("sonic_newton_gradient", DOFS, &[1, 4][..]),
                ("sonic_newton_gradient_norm", 1, &[5][..]),
            ])
            .map(|(arguments, (name, cells, predecessors))| {
                Ok(CudaKernelStage {
                    function: source.device.get_function(module, name)?,
                    grid: [(WORLDS * cells as u32).div_ceil(BLOCK), 1, 1],
                    block: [BLOCK, 1, 1],
                    shared_bytes: 0,
                    arguments,
                    predecessors,
                })
            })
            .collect::<Result<Vec<_>>>()?;
        if let Some(scatter) = &self.scatter {
            stages.push(scatter.stage(&[1, 4]));
        }
        Ok(stages)
    }

    pub(super) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        if let Some(transpose) = &self.transpose {
            transpose.compare_records(source)?;
        }
        if let Some(scatter) = &self.scatter {
            scatter.compare_records(source)?;
        }
        let dofs = |world| if routing.rows(world) > 0 { DOFS } else { 0 };
        Ok(
            compare(source, "initial_qfrc_constraint", self.force, DOFS, dofs)?
                + compare(source, "initial_grad", self.gradient, DOFS, dofs)?
                + compare(source, "initial_grad_dot", self.norm, 1, |world| {
                    usize::from(dofs(world) > 0)
                })?,
        )
    }
}
