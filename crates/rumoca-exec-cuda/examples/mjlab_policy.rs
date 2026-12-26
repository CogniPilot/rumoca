// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the generated learner against one recorded MJLab rollout.

mod mjlab_learner;

use rumoca_exec_cuda::CudaDriver;
use std::{error::Error, path::PathBuf};

fn main() -> Result<(), Box<dyn Error>> {
    let [build, capture, library]: [PathBuf; 3] = std::env::args_os()
        .skip(1)
        .map(PathBuf::from)
        .collect::<Vec<_>>()
        .try_into()
        .map_err(|_| "expected generated modules, MJLab capture and cuBLASLt library")?;
    mjlab_learner::run(
        &CudaDriver::new()?,
        &[build, capture, library],
        None,
        None,
        (None, None),
        mjlab_learner::Comparison::default(),
        false,
    )
}
