// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build a single resident replay of all regression updates.

use super::{
    Result,
    blas::{Blas, Matrix},
};
use rumoca_exec_cuda::{
    CUfunction, CUmodule, CudaDriver, CudaGraph, CudaGraphSection, CudaGraphStage,
    CudaKernelArgument, CudaKernelStage,
};

pub(super) const BLOCK: u32 = 256;

struct Kernel {
    function: CUfunction,
    grid: [u32; 3],
    arguments: Vec<CudaKernelArgument>,
}

pub(super) struct Plan<'d> {
    driver: &'d CudaDriver,
    module: CUmodule,
    kernels: Vec<Kernel>,
    products: Vec<[Matrix; 3]>,
    order: Vec<Option<usize>>,
}

impl<'d> Plan<'d> {
    pub(super) fn new(driver: &'d CudaDriver, module: CUmodule) -> Self {
        Self {
            driver,
            module,
            kernels: Vec::new(),
            products: Vec::new(),
            order: Vec::new(),
        }
    }

    pub(super) fn map(&mut self, name: &str, n: u32, args: Vec<CudaKernelArgument>) -> Result<()> {
        self.grid(name, [n.div_ceil(BLOCK), 1, 1], args)
    }

    pub(super) fn grid(
        &mut self,
        name: &str,
        grid: [u32; 3],
        arguments: Vec<CudaKernelArgument>,
    ) -> Result<()> {
        let function = self.driver.get_function(self.module, name)?;
        self.order.push(Some(self.kernels.len()));
        self.kernels.push(Kernel {
            function,
            grid,
            arguments,
        });
        Ok(())
    }

    pub(super) fn product(&mut self, a: Matrix, b: Matrix, out: Matrix) {
        self.products.push([a, b, out]);
        self.order.push(None);
    }

    pub(super) fn products(&self) -> &[[Matrix; 3]] {
        &self.products
    }

    pub(super) fn capture(&self, blas: &Blas) -> Result<CudaGraph<'d>> {
        let stages: Vec<_> = self
            .kernels
            .iter()
            .map(|k| {
                [CudaGraphStage::Kernel(CudaKernelStage {
                    function: k.function,
                    grid: k.grid,
                    block: [BLOCK, 1, 1],
                    shared_bytes: 0,
                    arguments: &k.arguments,
                    predecessors: &[],
                })]
            })
            .collect();
        let sections: Vec<_> = self
            .order
            .iter()
            .map(|op| match op {
                Some(index) => CudaGraphSection::Stages(&stages[*index]),
                None => CudaGraphSection::Capture,
            })
            .collect();
        // SAFETY: each section consumes checked device allocations from
        // Storage. All sections execute in order, including workspace reuse.
        // The caller retains the loaded module and library for graph replay.
        unsafe {
            self.driver
                .build_graph_with_capture(&sections, |ordinal, stream| {
                    let [a, b, out] = self.products()[ordinal];
                    blas.bind(stream)?;
                    blas.product(a, b, out)
                })
        }
    }
}
