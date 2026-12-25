// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Apply the live constraint transitions to a copy of the first Newton matrix.

use super::{MATRIX, PADDED, SECTOR, WARP, empty_scatter, empty_tensor, scatter::Scatter};
use crate::{
    Arg, BLOCK, CUdeviceptr, CUmodule, CUstream, CudaGraphStage, CudaKernelStage, ROWS, Result,
    Routing, Source, compare, compare_cells, row_update,
    warp_abi::{contiguous, domain},
    world_count, worlds,
};
use std::path::Path;

struct Layout {
    slots: u32,
    records: usize,
}

impl Layout {
    fn read(source: &Source<'_>, routing: &Routing) -> Result<Self> {
        let slots = u32::try_from(i64::from_le_bytes(
            source.words("post_line_hessian_slots", 1)?[0],
        ))?;
        let support = u32::try_from(i64::from_le_bytes(
            source.words("post_line_hessian_support", 1)?[0],
        ))?;
        if !(1..=ROWS as u32).contains(&slots) || !(1..=crate::DOFS as u32).contains(&support) {
            return Err("invalid incremental Hessian launch capacity".into());
        }
        for (world, widths) in routing.entries.chunks_exact(ROWS).enumerate() {
            if widths[..routing.rows(world)]
                .iter()
                .any(|&width| i64::from_le_bytes(width) > i64::from(support))
            {
                return Err("incremental Hessian row support exceeds reference capacity".into());
            }
        }
        let entries = (support * (support + 1) / 2).div_ceil(WARP);
        let per_thread = (ROWS as u32).div_ceil(slots) * entries;
        Ok(Self {
            slots,
            records: world_count() * (slots * WARP * per_thread) as usize,
        })
    }
}

pub(crate) struct Replay {
    init_matrix: CUdeviceptr,
    matrix: CUdeviceptr,
    fault: CUdeviceptr,
    counts: CUdeviceptr,
    module: CUmodule,
    slots: u32,
    arguments: Vec<Arg>,
    pub(crate) scatter: Scatter,
}

impl Replay {
    pub(crate) fn iteration(
        &self,
        source: &Source<'_>,
        resets: [usize; 2],
    ) -> Result<crate::iteration::Kernel> {
        crate::iteration::Kernel::linear(
            source,
            self.module,
            "sonic_newton_hessian_delta",
            self.slots * WARP,
            BLOCK,
            self.arguments.clone(),
            &[4, resets[0], resets[1]],
        )
    }

    pub(crate) fn capture_publish(&self, source: &Source<'_>, stream: CUstream) -> Result<()> {
        self.scatter.enqueue(source.device, stream)
    }

    pub(crate) fn reset_stages(&self) -> [CudaGraphStage<'static>; 2] {
        self.scatter.reset_stages()
    }

    pub(crate) fn check_fault(&self, source: &Source<'_>) -> Result<()> {
        let mut fault = [0; 4];
        source.device.copy_bytes_d2h(&mut fault, self.fault)?;
        if i32::from_le_bytes(fault) == 1 {
            return Err(crate::scatter_capacity::Overflow("incremental Hessian").into());
        }
        if fault != [0; 4] {
            return Err(format!(
                "incremental Hessian scatter failed with status {}",
                i32::from_le_bytes(fault)
            )
            .into());
        }
        Ok(())
    }

    pub(crate) fn search_inputs(&self) -> [CUdeviceptr; 2] {
        [self.matrix, self.counts]
    }

    pub(crate) fn prepare(
        source: &Source<'_>,
        routing: &Routing,
        initial: &super::Replay,
        rows: &row_update::Replay,
    ) -> Result<Self> {
        let layout = Layout::read(source, routing)?;
        let matrix = source.output(world_count() * MATRIX)?;
        let fault = source.upload(&[0_u32.to_le_bytes()], 0)?;
        let [radix, binned] = &initial.scatter_artifacts;
        let scatter = Scatter::prepare_producer(
            source,
            initial.module,
            Path::new(radix),
            Path::new(binned),
            source.capacities.delta(layout.records),
            matrix,
            world_count() * MATRIX,
        )?;
        let [state, ids, counts] = rows.hessian_inputs();
        // The resident grouped seed and incremental deployment share the sparse Jacobian descriptors.
        let topology = &initial.arguments[1][8..13];
        let mut arguments = vec![domain(
            &[world_count(), layout.slots as usize, WARP as usize],
            1,
        )];
        arguments.extend_from_slice(topology);
        arguments.extend([
            contiguous(state, 4, &[world_count(), ROWS]),
            empty_tensor(),
            contiguous(ids, 4, &[world_count(), ROWS]),
            contiguous(counts, 4, &[world_count()]),
            Arg::Unsigned(layout.slots),
            contiguous(matrix, 4, &[world_count(), PADDED, PADDED]),
            Arg::Unsigned(1),
            Arg::Unsigned(0),
            Arg::Address(fault),
            empty_scatter(),
            empty_scatter(),
            scatter.descriptor(),
        ]);
        Ok(Self {
            init_matrix: initial.matrix,
            matrix,
            fault,
            counts,
            module: initial.module,
            slots: layout.slots,
            arguments,
            scatter,
        })
    }

    pub(crate) fn extend_graph<'a>(
        &'a self,
        source: &Source<'_>,
        stages: &mut Vec<CudaGraphStage<'a>>,
    ) -> Result<()> {
        if !matches!(stages.len(), 22 | 23) {
            return Err(
                "incremental Hessian requires the first resident constraint and gradient update"
                    .into(),
            );
        }
        let copy = stages.len();
        stages.push(CudaGraphStage::Copy {
            source: self.init_matrix,
            destination: self.matrix,
            bytes: world_count() * MATRIX * size_of::<f32>(),
            predecessors: &[],
        });
        // Like the reference side stream, Hessian contributions only wait for the row update.
        stages.push(CudaGraphStage::Kernel(CudaKernelStage {
            function: source
                .device
                .get_function(self.module, "sonic_newton_hessian_delta")?,
            grid: [(worlds() * self.slots * WARP).div_ceil(BLOCK), 1, 1],
            block: [BLOCK, 1, 1],
            shared_bytes: 0,
            arguments: &self.arguments,
            predecessors: if copy == 22 { &[13, 22] } else { &[13, 23] },
        }));
        Ok(())
    }

    pub(crate) fn publish(&mut self, source: &Source<'_>) -> Result<()> {
        self.scatter.enqueue(source.device, CUstream::null())
    }

    pub(crate) fn compare(&self, source: &Source<'_>, routing: &Routing) -> Result<usize> {
        self.check_fault(source)?;
        self.scatter.report_record_count(source.device)?;
        let counts = compare(
            source,
            "post_line_quad_changed_count",
            self.counts,
            1,
            |_| 1,
        )?;
        let matrix = compare_cells(source, "post_line_h", self.matrix, MATRIX, |world, cell| {
            let row = cell / PADDED;
            let first_written_column = row / SECTOR as usize * SECTOR as usize;
            routing.rows(world) > 0 && cell % PADDED >= first_written_column
        })?;
        println!(
            "Newton incremental Hessian: {matrix} matrix values and {counts} transition counters matched bitwise"
        );
        Ok(counts + matrix)
    }
}
