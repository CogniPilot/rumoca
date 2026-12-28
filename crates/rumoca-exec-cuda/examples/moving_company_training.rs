// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Native Rumoca training and sensitivity checks for the stair curriculum.
#![allow(unsafe_code)]
mod action_targets;
mod moving_company;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    moving_company::run()
}
