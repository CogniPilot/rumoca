// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Plan stages of the learner that come from more than one module.

use super::{CUmodule, Plan, Result};
use rumoca_exec_cuda::CudaKernelArgument;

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
        args: Vec<CudaKernelArgument>,
    ) -> Result<()> {
        let function = self.driver.get_function(self.module, name)?;
        self.kernel(function, [n.div_ceil(32), 1, 1], [32, 1, 1], 0, args);
        Ok(())
    }
}
