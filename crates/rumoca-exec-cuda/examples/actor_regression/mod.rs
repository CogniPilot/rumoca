// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Dense network operators used by both policy rollout and regression.
pub(crate) mod blas;
pub(crate) mod difference;
pub(crate) mod graph;
mod lt;
pub(crate) mod network;
pub(crate) mod normalized;
mod precision;
pub(crate) mod reflection;
pub(crate) mod region;
pub(crate) mod rollout;
pub(crate) mod storage;
pub(crate) mod train;
pub(crate) mod value;

use graph::Plan;
use rumoca_exec_cuda::{CUdeviceptr as Ptr, CUmodule, CudaKernelArgument};
use std::error::Error;

type Result<T> = std::result::Result<T, Box<dyn Error>>;

// Only the resident learner switches modules while assembling a single graph.
impl Plan<'_> {
    pub(crate) fn bind_module(&mut self, module: CUmodule) {
        self.module = module;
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

    fn supports(&self, name: &str) -> Result<bool> {
        Ok(self.driver.has_function(self.module, name)?)
    }
}
