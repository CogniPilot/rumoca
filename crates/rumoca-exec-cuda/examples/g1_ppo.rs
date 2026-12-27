// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Replay both G1 physics graphs under the same GPU PPO update.

#![allow(unsafe_code)]

mod g1_training;
mod mjlab_learner;
mod rollout_samples;

use clap::Parser;
use g1_training::{Args, Result};

fn main() -> Result<()> {
    g1_training::train(Args::parse())
}
