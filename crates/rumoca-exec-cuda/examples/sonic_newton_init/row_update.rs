// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Publish tracked scalar constraints from the live Newton line search.

mod prefix;

use crate::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, ROWS, Result,
    Routing, Source, State, UNWRITTEN, contact_rows, iteration::Ownership, line, row_cells,
    warp_abi::contiguous, warp_abi::domain, world_count, worlds,
};
use prefix::Prefix;
use std::{ffi::OsString, path::Path};

pub(crate) struct Deployment<'a> {
    pub(crate) artifact: &'a Path,
    pub(crate) ordered: Option<(&'a Path, &'a Path)>,
}

pub(crate) struct Replay {
    candidate: Update,
    reference: Option<Update>,
    reset: (CUmodule, &'static str),
}

struct Update {
    prefix: Option<Prefix>,
    module: CUmodule,
    entry: String,
    lanes: u32,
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

fn bind_rows(source: &Source<'_>, module: CUmodule, entry: &str, args: &mut [Arg]) -> Result<u32> {
    // A deterministic counter reservation is indexed by physical thread.
    // The atomic launch can visit several rows from the same lane.
    let lanes = if source.atomic_scatter {
        Ownership::Sparse.live_width(source, module, entry, BLOCK, source.row_budget, 0)?
    } else {
        source.row_budget
    };
    args[0] = domain(&[world_count(), lanes as usize], 1);
    args[13] = Arg::Unsigned(lanes);
    Ok(lanes)
}

impl Replay {
    pub(crate) fn initial_rows(
        &self,
        source: &Source<'_>,
        products: &crate::setup::Products,
    ) -> Result<crate::iteration::Kernel> {
        let mut args = self.candidate.arguments.clone();
        args[14] = field(products.residual, ROWS);
        args[16] = contiguous(products.done, 1, &[world_count()]);
        args[17] = field(products.force, ROWS);
        args[18] = field(products.state, ROWS);
        // No tracked changes on the first pass. The five inactive adjoint
        // descriptors follow the deterministic launch's phase and fault fields.
        args.extend([Arg::Unsigned(1), Arg::Unsigned(0), Arg::Address(0)]);
        args.extend((0..5).map(|_| Arg::Aggregate(Box::new([0; 4]))));
        let entry = "sonic_newton_initial_rows";
        let lanes = bind_rows(source, self.candidate.module, entry, &mut args)?;
        crate::iteration::Kernel::linear(
            source,
            self.candidate.module,
            entry,
            lanes,
            BLOCK,
            args,
            &[],
        )
    }

    pub(crate) fn outputs(&self) -> [CUdeviceptr; 2] {
        [self.candidate.force, self.candidate.state]
    }

    pub(crate) fn iteration(
        &self,
        source: &Source<'_>,
        done: CUdeviceptr,
    ) -> Result<[crate::iteration::Kernel; 2]> {
        let [
            _,
            CudaGraphStage::Kernel(reset),
            CudaGraphStage::Kernel(update),
        ] = self.candidate.stages(source, self.reset, &[2], &[3])?
        else {
            return Err("invalid Newton row launch layout".into());
        };
        let mut args = self.candidate.arguments.clone();
        args[16] = contiguous(done, 1, &[world_count()]);
        Ok([
            crate::iteration::Kernel::rebind(reset, self.candidate.reset_arguments.to_vec()),
            crate::iteration::Kernel::rebind(update, args),
        ])
    }

    pub(crate) fn hessian_inputs(&self) -> [CUdeviceptr; 3] {
        [
            self.candidate.state,
            self.candidate.ids,
            self.candidate.quadratic,
        ]
    }

    pub(crate) fn gradient_inputs(&self) -> (CUdeviceptr, CUdeviceptr) {
        (self.candidate.force, self.candidate.changes)
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        routing: &Routing,
        state: &State,
        active: CUdeviceptr,
        line: &line::Replay,
        deployment: Deployment<'_>,
        args: &mut impl Iterator<Item = OsString>,
    ) -> Result<Self> {
        let reset_module = source.device.load_cubin(deployment.artifact)?;
        let marker = source
            .device
            .optional_global_u32(reset_module, "SonicOrderedRowsV1")?;
        if marker != deployment.ordered.map(|_| 128) {
            return Err("row kernel and counter deployment disagree".into());
        }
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
                deployment.ordered,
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
                deployment.ordered,
            )?,
            reference,
            reset: (reset_module, "sonic_newton_reset_row_changes"),
        })
    }

    pub(crate) fn extend_graph<'a>(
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
                .stages(source, self.reset, &[10], &[11, 12])?,
        );
        Ok(())
    }

    pub(crate) fn with_passes<T>(
        &self,
        source: &Source<'_>,
        stages: &[CudaGraphStage<'_>],
        index: usize,
        build: impl FnOnce(&[CudaGraphStage<'_>]) -> Result<T>,
    ) -> Result<T> {
        self.candidate.with_passes(source, stages, index, build)
    }

    pub(crate) fn check_fault(&self, source: &Source<'_>) -> Result<()> {
        if let Some(prefix) = &self.candidate.prefix {
            prefix.check_fault(source.device)?;
        }
        Ok(())
    }

    pub(crate) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        let reference = self
            .reference
            .as_ref()
            .ok_or("missing diagnostic row update")?;
        // Older row-only captures don't include the separate Warp solver module.
        let solver = source.root.join("warp_solver.cubin");
        let reset = if solver.try_exists()? {
            (
                source.device.load_cubin(&solver)?,
                "_zero_change_counters_1e273adc_cuda_kernel_forward",
            )
        } else {
            self.reset
        };
        let stages = reference.stages(source, reset, &[], &[0, 1])?;
        let graph = reference.with_passes(source, &stages, 2, |nodes| {
            Ok(unsafe { source.device.build_graph(nodes) }?)
        })?;
        unsafe { graph.enqueue(CUstream::null()) }?;
        source.device.synchronize()?;
        self.check_fault(source)?;
        if let Some(prefix) = &reference.prefix {
            prefix.check_fault(source.device)?;
        }
        let mut total = 0;
        for (name, actual, expected) in [
            ("force", self.candidate.force, reference.force),
            ("state", self.candidate.state, reference.state),
        ] {
            let values = equal_words(source, name, actual, expected, row_cells())?;
            total += check_row_padding(routing, name, &values)?;
        }
        let (quadratic, stable) = self.compare_changes(source, routing, reference)?;
        let mode = if reference.prefix.is_some() {
            "ordered"
        } else {
            "sorted"
        };
        total += 2 * world_count() + quadratic;
        println!(
            "Newton row update: {total} matching values, {quadratic} {mode} quadratic transitions, \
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
            world_count(),
        )?;
        let counts = equal_words(
            source,
            "quadratic change count",
            self.candidate.quadratic,
            oracle.quadratic,
            world_count(),
        )?;
        let mut candidate = words(source, self.candidate.ids, row_cells())?;
        let mut reference = words(source, oracle.ids, row_cells())?;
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
            let ordered = self.candidate.prefix.is_some();
            let actual =
                canonical_ids(&mut candidate[start..start + ROWS], count, active, ordered)?;
            let expected =
                canonical_ids(&mut reference[start..start + ROWS], count, active, ordered)?;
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
    fn with_passes<T>(
        &self,
        source: &Source<'_>,
        stages: &[CudaGraphStage<'_>],
        index: usize,
        build: impl FnOnce(&[CudaGraphStage<'_>]) -> Result<T>,
    ) -> Result<T> {
        match &self.prefix {
            Some(prefix) => prefix.expand(source.device, stages, index, build),
            None => build(stages),
        }
    }

    fn new(
        source: &Source<'_>,
        module: CUmodule,
        entry: String,
        init_state: CUdeviceptr,
        inputs: &Inputs,
        (residual, exhausted): (CUdeviceptr, CUdeviceptr),
        ordered: Option<(&Path, &Path)>,
    ) -> Result<Self> {
        let [force, state, ids] = [
            source.output(row_cells())?,
            source.output(row_cells())?,
            source.output(row_cells())?,
        ];
        let quadratic = source.output(world_count())?;
        let prefix = ordered
            .map(|(radix, counter)| {
                Prefix::prepare(
                    source.device,
                    radix,
                    counter,
                    world_count(),
                    source.row_budget as usize,
                    quadratic,
                )
            })
            .transpose()?;
        let changes = source.output(world_count())?;
        let mut arguments = inputs.parameters.clone();
        if ordered.is_some() && source.atomic_scatter {
            return Err("ordered row counter needs one physical lane per row".into());
        }
        let lanes = bind_rows(source, module, &entry, &mut arguments)?;
        arguments.extend([
            field(residual, ROWS),
            contiguous(exhausted, 1, &[world_count()]),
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
            prefix,
            module,
            entry,
            lanes,
            state,
            force,
            ids,
            quadratic,
            changes,
            init_state,
            arguments,
            reset_arguments: [
                domain(&[world_count()], 1),
                field(quadratic, 0),
                field(changes, 0),
            ],
        })
    }

    fn stages<'a>(
        &'a self,
        source: &Source<'_>,
        (reset_module, reset_entry): (CUmodule, &str),
        reset_predecessors: &'a [usize],
        predecessors: &'a [usize],
    ) -> Result<[CudaGraphStage<'a>; 3]> {
        Ok([
            CudaGraphStage::Copy {
                source: self.init_state,
                destination: self.state,
                bytes: row_cells() * size_of::<i32>(),
                predecessors: &[],
            },
            CudaGraphStage::Kernel(CudaKernelStage {
                function: source.device.get_function(reset_module, reset_entry)?,
                grid: [worlds().div_ceil(BLOCK), 1, 1],
                block: [BLOCK, 1, 1],
                shared_bytes: 0,
                arguments: &self.reset_arguments,
                predecessors: reset_predecessors,
            }),
            CudaGraphStage::Kernel(CudaKernelStage {
                function: source.device.get_function(self.module, &self.entry)?,
                grid: [(worlds() * self.lanes).div_ceil(BLOCK), 1, 1],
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
        contiguous(pointer, 4, &[world_count()])
    } else {
        contiguous(pointer, 4, &[world_count(), width])
    }
}

fn common_inputs(
    source: &Source<'_>,
    routing: &Routing,
    rows: &contact_rows::Parameters,
    active: CUdeviceptr,
) -> Result<Inputs> {
    let types = source.witness::<4>("type", row_cells())?;
    for (world, values) in types.as_chunks::<ROWS>().0.iter().enumerate() {
        if values[..routing.rows(world)]
            .iter()
            .any(|&kind| !(0..=6).contains(&i32::from_le_bytes(kind)))
        {
            return Err(
                format!("unsupported constraint type in sparse pyramidal world {world}").into(),
            );
        }
    }
    let done: Vec<_> = (0..world_count())
        .map(|world| [u8::from(routing.initially_done(world))])
        .collect();
    let parameters = vec![
        domain(&[world_count(), ROWS], 1),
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
        done: contiguous(source.upload(&done, 0)?, 1, &[world_count()]),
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
    for (world, row) in values.as_chunks::<ROWS>().0.iter().enumerate() {
        let active = routing.rows(world);
        if row[active..].iter().any(|&word| word != UNWRITTEN) {
            return Err(format!("row update wrote inactive {name} in world {world}").into());
        }
        total += active;
    }
    Ok(total)
}

fn canonical_ids(row: &mut [u32], count: usize, active: usize, ordered: bool) -> Result<&[u32]> {
    let (ids, padding) = row
        .split_at_mut_checked(count)
        .ok_or("changed row count exceeds capacity")?;
    if padding.iter().any(|&word| word != UNWRITTEN) {
        return Err("row update wrote past the changed row count".into());
    }
    if !ordered {
        ids.sort_unstable();
    }
    if ids.last().is_some_and(|&id| id as usize >= active)
        || ids.windows(2).any(|pair| pair[0] >= pair[1])
    {
        return Err("row update published invalid, duplicate or misordered IDs".into());
    }
    Ok(ids)
}

#[cfg(test)]
mod tests {
    use super::{UNWRITTEN, canonical_ids};

    #[test]
    fn ordered_updates_cannot_hide_permutations() {
        let mut row = [2, 0, UNWRITTEN];
        assert!(canonical_ids(&mut row, 2, 3, true).is_err());
        assert_eq!(canonical_ids(&mut row, 2, 3, false).unwrap(), &[0, 2]);
        assert_eq!(canonical_ids(&mut row, 2, 3, true).unwrap(), &[0, 2]);
    }

    #[test]
    fn changed_ids_check_padding_counts_and_bounds() {
        for ordered in [false, true] {
            assert!(canonical_ids(&mut [0, 0], 2, 2, ordered).is_err());
            assert!(canonical_ids(&mut [0, 1], 1, 2, ordered).is_err());
            assert!(canonical_ids(&mut [1], 1, 1, ordered).is_err());
            assert!(canonical_ids(&mut [0], 2, 1, ordered).is_err());
            assert!(canonical_ids(&mut [UNWRITTEN], 0, 0, ordered).is_ok());
        }
    }
}
