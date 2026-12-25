// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Publish tracked scalar constraints from the live Newton line search.

use super::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, ROWS, Result,
    Routing, Source, State, UNWRITTEN, WORLDS, contact_rows, line, warp_abi::contiguous,
    warp_abi::domain,
};
use std::{ffi::OsString, path::Path};

const WORLD_COUNT: usize = WORLDS as usize;
const ROW_COUNT: usize = WORLD_COUNT * ROWS;

pub(super) struct Replay {
    candidate: Update,
    reference: Option<Update>,
    reset_module: CUmodule,
}

struct Update {
    module: CUmodule,
    entry: String,
    state: CUdeviceptr,
    force: CUdeviceptr,
    ids: CUdeviceptr,
    quadratic: CUdeviceptr,
    changes: CUdeviceptr,
    init_state: CUdeviceptr,
    arguments: Vec<Arg>,
    reset_arguments: [Arg; 3],
}

struct Inputs {
    parameters: Vec<Arg>,
    done: Arg,
}

impl Replay {
    pub(super) fn outputs(&self) -> [CUdeviceptr; 2] {
        [self.candidate.force, self.candidate.state]
    }

    pub(super) fn iteration(
        &self,
        source: &Source<'_>,
        done: CUdeviceptr,
    ) -> Result<[crate::iteration::Kernel; 2]> {
        let [
            _,
            CudaGraphStage::Kernel(reset),
            CudaGraphStage::Kernel(update),
        ] = self
            .candidate
            .stages(source, self.reset_module, &[2], &[3])?
        else {
            return Err("invalid Newton row launch layout".into());
        };
        let mut args = self.candidate.arguments.clone();
        args[16] = contiguous(done, 1, &[WORLD_COUNT]);
        Ok([
            crate::iteration::Kernel::rebind(reset, self.candidate.reset_arguments.to_vec()),
            crate::iteration::Kernel::rebind(update, args),
        ])
    }

    pub(super) fn hessian_inputs(&self) -> [CUdeviceptr; 3] {
        [
            self.candidate.state,
            self.candidate.ids,
            self.candidate.quadratic,
        ]
    }

    pub(super) fn gradient_inputs(&self) -> (CUdeviceptr, CUdeviceptr) {
        (self.candidate.force, self.candidate.changes)
    }

    pub(super) fn prepare(
        source: &Source<'_>,
        routing: &Routing,
        state: &State,
        active: CUdeviceptr,
        line: &line::Replay,
        artifact: &Path,
        args: &mut impl Iterator<Item = OsString>,
    ) -> Result<Self> {
        let reset_module = source.device.load_cubin(artifact)?;
        let inputs = common_inputs(source, routing, &state.rows, active)?;
        let reference = source.reference(|| {
            let reference = args.next().ok_or("missing pinned row update cubin")?;
            let reference_entry = args
                .next()
                .ok_or("missing pinned row update symbol")?
                .into_string()
                .map_err(|_| "invalid pinned row update symbol")?;
            let reference_module = source.device.load_cubin(Path::new(&reference))?;
            Update::new(
                source,
                reference_module,
                reference_entry,
                state.row_state,
                &inputs,
                line.reference_row_inputs()?,
            )
        })?;
        Ok(Self {
            candidate: Update::new(
                source,
                reset_module,
                "sonic_newton_update_rows".into(),
                state.row_state,
                &inputs,
                line.row_inputs(),
            )?,
            reference,
            reset_module,
        })
    }

    pub(super) fn extend_graph<'a>(
        &'a self,
        source: &Source<'_>,
        stages: &mut Vec<CudaGraphStage<'a>>,
    ) -> Result<()> {
        // Indices 10, 11 and 12 are line search, state copy and counter reset.
        if stages.len() != 11 {
            return Err("tracked row update requires the resident first line search".into());
        }
        stages.extend(
            self.candidate
                .stages(source, self.reset_module, &[10], &[11, 12])?,
        );
        Ok(())
    }

    pub(super) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        let reference = self
            .reference
            .as_ref()
            .ok_or("missing diagnostic row update")?;
        let stages = reference.stages(source, self.reset_module, &[], &[0, 1])?;
        let graph = unsafe { source.device.build_graph(&stages) }?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        source.device.synchronize()?;
        let mut total = 0;
        for (name, actual, expected) in [
            ("force", self.candidate.force, reference.force),
            ("state", self.candidate.state, reference.state),
        ] {
            let values = equal_words(source, name, actual, expected, ROW_COUNT)?;
            total += check_row_padding(routing, name, &values)?;
        }
        let (quadratic, stable) = self.compare_changes(source, routing, reference)?;
        total += 2 * WORLD_COUNT + quadratic;
        println!(
            "Newton row update: {total} matching values, {quadratic} quadratic transitions, \
             {stable} active worlds with unchanged state"
        );
        Ok(total)
    }

    fn compare_changes(
        &self,
        source: &Source<'_>,
        routing: &Routing,
        oracle: &Update,
    ) -> Result<(usize, usize)> {
        let state_counts = equal_words(
            source,
            "state change count",
            self.candidate.changes,
            oracle.changes,
            WORLD_COUNT,
        )?;
        let counts = equal_words(
            source,
            "quadratic change count",
            self.candidate.quadratic,
            oracle.quadratic,
            WORLD_COUNT,
        )?;
        let mut candidate = words(source, self.candidate.ids, ROW_COUNT)?;
        let mut reference = words(source, oracle.ids, ROW_COUNT)?;
        let mut quadratic_total = 0;
        let mut stable = 0;
        for (world, (count, state_count)) in counts.into_iter().zip(state_counts).enumerate() {
            let count = count as usize;
            let active = routing.rows(world);
            if state_count as usize > active + usize::from(active > 0)
                || count > state_count as usize
            {
                return Err(
                    format!("invalid constraint transition counts in world {world}").into(),
                );
            }
            let start = world * ROWS;
            let actual = canonical_ids(&mut candidate[start..start + ROWS], count, active)?;
            let expected = canonical_ids(&mut reference[start..start + ROWS], count, active)?;
            if actual != expected {
                return Err(format!("quadratic transitions differ in world {world}").into());
            }
            quadratic_total += count;
            stable += usize::from(active > 0 && state_count == 0);
        }
        Ok((quadratic_total, stable))
    }
}

impl Update {
    fn new(
        source: &Source<'_>,
        module: CUmodule,
        entry: String,
        init_state: CUdeviceptr,
        inputs: &Inputs,
        (residual, exhausted): (CUdeviceptr, CUdeviceptr),
    ) -> Result<Self> {
        let [force, state, ids] = [
            source.output(ROW_COUNT)?,
            source.output(ROW_COUNT)?,
            source.output(ROW_COUNT)?,
        ];
        let quadratic = source.output(WORLD_COUNT)?;
        let changes = source.output(WORLD_COUNT)?;
        let mut arguments = inputs.parameters.clone();
        arguments.extend([
            field(residual, ROWS),
            contiguous(exhausted, 1, &[WORLD_COUNT]),
            inputs.done.clone(),
            field(force, ROWS),
            field(state, ROWS),
            field(ids, ROWS),
            field(quadratic, 0),
            field(changes, 0),
            empty(),
            empty(),
            empty(),
        ]);
        Ok(Self {
            module,
            entry,
            state,
            force,
            ids,
            quadratic,
            changes,
            init_state,
            arguments,
            reset_arguments: [
                domain(&[WORLD_COUNT], 1),
                field(quadratic, 0),
                field(changes, 0),
            ],
        })
    }

    fn stages<'a>(
        &'a self,
        source: &Source<'_>,
        reset_module: CUmodule,
        reset_predecessors: &'a [usize],
        predecessors: &'a [usize],
    ) -> Result<[CudaGraphStage<'a>; 3]> {
        Ok([
            CudaGraphStage::Copy {
                source: self.init_state,
                destination: self.state,
                bytes: ROW_COUNT * size_of::<i32>(),
                predecessors: &[],
            },
            CudaGraphStage::Kernel(CudaKernelStage {
                function: source
                    .device
                    .get_function(reset_module, "sonic_newton_reset_row_changes")?,
                grid: [WORLDS.div_ceil(BLOCK), 1, 1],
                block: [BLOCK, 1, 1],
                shared_bytes: 0,
                arguments: &self.reset_arguments,
                predecessors: reset_predecessors,
            }),
            CudaGraphStage::Kernel(CudaKernelStage {
                function: source.device.get_function(self.module, &self.entry)?,
                grid: [(ROW_COUNT as u32).div_ceil(BLOCK), 1, 1],
                block: [BLOCK, 1, 1],
                shared_bytes: 0,
                arguments: &self.arguments,
                predecessors,
            }),
        ])
    }
}

fn empty() -> Arg {
    contiguous(0, 4, &[])
}

fn field(pointer: CUdeviceptr, width: usize) -> Arg {
    if width == 0 {
        contiguous(pointer, 4, &[WORLD_COUNT])
    } else {
        contiguous(pointer, 4, &[WORLD_COUNT, width])
    }
}

fn common_inputs(
    source: &Source<'_>,
    routing: &Routing,
    rows: &contact_rows::Parameters,
    active: CUdeviceptr,
) -> Result<Inputs> {
    let types = source.witness::<4>("type", ROW_COUNT)?;
    for (world, values) in types.chunks_exact(ROWS).enumerate() {
        if values[..routing.rows(world)]
            .iter()
            .any(|&kind| !(0..=6).contains(&i32::from_le_bytes(kind)))
        {
            return Err(
                format!("unsupported constraint type in sparse pyramidal world {world}").into(),
            );
        }
    }
    let done: Vec<_> = (0..WORLD_COUNT)
        .map(|world| [u8::from(routing.initially_done(world))])
        .collect();
    let parameters = vec![
        domain(&[WORLD_COUNT, ROWS], 1),
        empty(),
        field(routing.counts.equalities, 0),
        field(routing.counts.frictions, 0),
        field(active, 0),
        empty(),
        empty(),
        empty(),
        field(rows.kind, ROWS),
        empty(),
        field(rows.diagonal, ROWS),
        field(rows.friction, ROWS),
        Arg::Unsigned(ROWS as u32),
        Arg::Unsigned(ROWS as u32),
    ];
    Ok(Inputs {
        parameters,
        done: contiguous(source.upload(&done, 0)?, 1, &[WORLD_COUNT]),
    })
}

fn words(source: &Source<'_>, pointer: CUdeviceptr, count: usize) -> Result<Vec<u32>> {
    let mut bytes = vec![0; count * size_of::<u32>()];
    source.device.copy_bytes_d2h(&mut bytes, pointer)?;
    Ok(bytes
        .as_chunks()
        .0
        .iter()
        .map(|&word| u32::from_le_bytes(word))
        .collect())
}

fn equal_words(
    source: &Source<'_>,
    name: &str,
    actual: CUdeviceptr,
    expected: CUdeviceptr,
    count: usize,
) -> Result<Vec<u32>> {
    let actual = words(source, actual, count)?;
    let expected = words(source, expected, count)?;
    if let Some(index) = actual.iter().zip(&expected).position(|(a, b)| a != b) {
        return Err(format!(
            "row update {name} index {index}: expected {:08x}, got {:08x}",
            expected[index], actual[index]
        )
        .into());
    }
    Ok(actual)
}

fn check_row_padding(routing: &Routing, name: &str, values: &[u32]) -> Result<usize> {
    let mut total = 0;
    for (world, row) in values.chunks_exact(ROWS).enumerate() {
        let active = routing.rows(world);
        if row[active..].iter().any(|&word| word != UNWRITTEN) {
            return Err(format!("row update wrote inactive {name} in world {world}").into());
        }
        total += active;
    }
    Ok(total)
}

fn canonical_ids(row: &mut [u32], count: usize, active: usize) -> Result<&[u32]> {
    let (ids, padding) = row.split_at_mut(count);
    if padding.iter().any(|&word| word != UNWRITTEN) {
        return Err("row update wrote past the changed row count".into());
    }
    ids.sort_unstable();
    if ids.last().is_some_and(|&id| id as usize >= active)
        || ids.windows(2).any(|pair| pair[0] == pair[1])
    {
        return Err("row update published invalid or duplicate IDs".into());
    }
    Ok(ids)
}
