// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build a single resident replay of all regression updates.

use super::{
    Ptr, Result,
    blas::{Blas, Matrix, Storage, geometry::Geometry},
    network::Layer,
};
use rumoca_exec_cuda::{
    CUfunction, CUmodule, CudaDriver, CudaGraph, CudaGraphSection, CudaGraphStage,
    CudaKernelArgument,
    CudaKernelArgument::{Address as A, Unsigned as U},
    CudaKernelStage,
};

pub(crate) const BLOCK: u32 = 256;

#[derive(Clone, Copy)]
pub(super) struct ActivationPlan {
    pub(super) product: (Storage, Storage),
    pub(super) next: Storage,
    pub(super) round: bool,
}

impl ActivationPlan {
    /// Mirrored policy regression always works on a packed batch.
    pub(super) const REGRESSION: Self = Self {
        product: (Storage::Bfloat, Storage::Bfloat),
        next: Storage::Bfloat,
        round: false,
    };

    pub(super) fn storage(self) -> [Storage; 3] {
        let (x, y) = self.product;
        [x, y, self.next]
    }

    pub(super) fn round(self) -> bool {
        self.round
    }
}

struct Kernel {
    function: CUfunction,
    grid: [u32; 3],
    block: [u32; 3],
    shared_bytes: u32,
    arguments: Vec<CudaKernelArgument>,
}

pub(crate) struct Plan<'d> {
    driver: &'d CudaDriver,
    module: CUmodule,
    kernels: Vec<Kernel>,
    products: Vec<([Matrix; 3], u32)>,
    order: Vec<Option<usize>>,
}

impl<'d> Plan<'d> {
    pub(crate) fn new(driver: &'d CudaDriver, module: CUmodule) -> Self {
        Self {
            driver,
            module,
            kernels: Vec::new(),
            products: Vec::new(),
            order: Vec::new(),
        }
    }

    pub(crate) fn bind_module(&mut self, module: CUmodule) {
        self.module = module;
    }

    pub(crate) fn map(&mut self, name: &str, n: u32, args: Vec<CudaKernelArgument>) -> Result<()> {
        self.grid(name, [n.div_ceil(BLOCK), 1, 1], args)
    }

    /// A bulky per-world operator needs enough independent blocks to cover the
    /// device even when only a few thousand worlds are active.
    pub(crate) fn map_worlds(
        &mut self,
        name: &str,
        n: u32,
        block: u32,
        args: Vec<CudaKernelArgument>,
    ) -> Result<()> {
        if !(1..=32).contains(&block) {
            return Err("expected 1 to 32 independent task rows".into());
        }
        let function = self.driver.get_function(self.module, name)?;
        self.kernel(function, [n.div_ceil(block), 1, 1], [block, 1, 1], 0, args);
        Ok(())
    }

    pub(crate) fn grid(
        &mut self,
        name: &str,
        grid: [u32; 3],
        arguments: Vec<CudaKernelArgument>,
    ) -> Result<()> {
        self.grid_shared(name, grid, 0, arguments)
    }

    pub(super) fn supports(&self, name: &str) -> Result<bool> {
        Ok(self.driver.has_function(self.module, name)?)
    }

    pub(super) fn grid_shared(
        &mut self,
        name: &str,
        grid: [u32; 3],
        shared_bytes: u32,
        arguments: Vec<CudaKernelArgument>,
    ) -> Result<()> {
        let function = self.driver.get_function(self.module, name)?;
        self.kernel(function, grid, [BLOCK, 1, 1], shared_bytes, arguments);
        Ok(())
    }

    pub(crate) fn kernel(
        &mut self,
        function: CUfunction,
        grid: [u32; 3],
        block: [u32; 3],
        shared_bytes: u32,
        arguments: Vec<CudaKernelArgument>,
    ) {
        self.order.push(Some(self.kernels.len()));
        self.kernels.push(Kernel {
            function,
            grid,
            block,
            shared_bytes,
            arguments,
        });
    }

    pub(super) fn product(&mut self, a: Matrix, b: Matrix, out: Matrix) {
        self.grouped([a, b, out], 1);
    }
    pub(super) fn grouped(&mut self, matrices: [Matrix; 3], count: u32) {
        self.products.push((matrices, count));
        self.order.push(None);
    }

    pub(super) fn products(&self) -> &[([Matrix; 3], u32)] {
        &self.products
    }

    pub(crate) fn capture(&self, blas: &Blas) -> Result<CudaGraph<'d>> {
        let stages: Vec<_> = self
            .kernels
            .iter()
            .map(|k| {
                [CudaGraphStage::Kernel(CudaKernelStage {
                    function: k.function,
                    grid: k.grid,
                    block: k.block,
                    shared_bytes: k.shared_bytes,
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
        // the rollout or regression session. All sections execute in order, including workspace reuse.
        // The caller retains the loaded module and library for graph replay.
        unsafe {
            self.driver
                .build_graph_with_capture(&sections, |ordinal, stream| {
                    blas.bind(stream)?;
                    let (matrices, count) = self.products()[ordinal];
                    blas.grouped(matrices, count)
                })
        }
    }
}

/// Bind one layer identically for an observation sweep and for parameter fitting.
pub(super) struct Forward {
    pub input: Ptr,
    pub params: Ptr,
    pub packed: Ptr,
    pub product: Ptr,
    pub next: Option<Ptr>,
    pub slope: Ptr,
    pub prediction: Ptr,
    pub state: Ptr,
}

impl Forward {
    pub(super) fn forward(
        self,
        plan: &mut Plan<'_>,
        l: Layer,
        rows: u32,
        precision: ActivationPlan,
    ) -> Result<()> {
        let [input, output, _] = precision.storage();
        let matrices = [
            Matrix::new(self.input, rows, l.inputs).stored(input),
            Matrix::new(
                self.packed + input.bytes() * u64::from(l.start),
                l.inputs,
                l.outputs,
            )
            .stored(input),
            Matrix::new(self.product, rows, l.outputs).stored(output),
        ];
        let [x, weights, result] = matrices;
        if rows == 1 && output == Storage::Float && l.outputs > 1 {
            Geometry::check(matrices)?;
            // Small reductions and reductions fused into a concatenation
            // accumulate in index order. The other products use a warp.
            let lanes = if l.inputs < 32 || l.stride != l.outputs {
                1
            } else {
                32
            };
            plan.grid(
                "fit_vector",
                [l.outputs.div_ceil(BLOCK / lanes), 1, 1],
                vec![
                    A(x.data),
                    A(weights.data),
                    A(result.data),
                    U(l.inputs),
                    U(l.outputs),
                    U(input.bytes() as u32),
                    U(lanes),
                    A(self.state),
                ],
            )?;
        } else {
            plan.product(x, weights, result);
        }
        self.activate(plan, l, rows, precision)
    }

    pub(super) fn activate(
        self,
        plan: &mut Plan<'_>,
        l: Layer,
        rows: u32,
        precision: ActivationPlan,
    ) -> Result<()> {
        let [input, output, next] = precision.storage();
        let round = precision.round();
        let prediction = if self.next.is_none() {
            self.prediction
        } else {
            0
        };
        let mut args = vec![
            A(self.product),
            A(self.params + 4 * u64::from(l.start + l.weights())),
            A(self.next.unwrap_or(0)),
            A(self.slope),
            A(prediction),
            U(rows),
            U(l.outputs),
            U(l.stride),
            U(l.activation as u32),
            A(self.state),
        ];
        let name = if [input, output, next] == [Storage::Bfloat; 3] && !round {
            "fit_activate"
        } else {
            args.extend([
                U(output.bytes() as u32),
                U(next.bytes() as u32),
                U(round.into()),
            ]);
            "fit_apply"
        };
        plan.map(name, rows * l.outputs, args)
    }
}
