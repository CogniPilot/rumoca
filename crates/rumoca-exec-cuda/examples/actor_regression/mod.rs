// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Dense network operators used by both policy rollout and regression.
pub(crate) mod blas;
pub(crate) mod difference;
pub(crate) mod graph;
pub(crate) mod network;
pub(crate) mod normalized;
mod precision;
pub(crate) mod reflection;
pub(crate) mod rollout;
pub(crate) mod storage;
pub(crate) mod train;
pub(crate) mod value;

use rumoca_exec_cuda::CUdeviceptr as Ptr;
use std::error::Error;

type Result<T> = std::result::Result<T, Box<dyn Error>>;
