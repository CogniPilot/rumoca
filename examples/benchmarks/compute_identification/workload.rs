// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Descriptors emitted by the placement target. A map family may have
//! several distinct invocations, each with different live producers.

use super::Result;

#[derive(Clone, Copy, Debug)]
pub(crate) struct Profile {
    pub instructions: u64,
    pub edges: u64,
    pub depth: u64,
    pub scalar_bits: u64,
    pub temporary_bits: u64,
    pub input_bits: u64,
    pub scalar_bit_steps: u64,
    pub reuse: u64,
    pub indexed_reads: u64,
    pub indexed_writes: u64,
    pub mul: u64,
    pub add: u64,
    pub simple: bool,
}

#[derive(Debug)]
pub(crate) struct Map {
    pub family: u32,
    pub points: u32,
    pub output: (&'static str, usize),
    pub inputs: &'static [(usize, &'static str, usize)],
    pub profile: Profile,
}

#[derive(Clone, Copy, Debug)]
pub(crate) enum Input {
    Argument(usize),
    Stage(usize),
}

#[derive(Debug)]
pub(crate) struct Invocation {
    pub family: u32,
    pub inputs: &'static [Input],
}

#[derive(Debug)]
pub(crate) struct Composition {
    pub family: u32,
    pub stages: &'static [Invocation],
    pub results: &'static [usize],
}

impl Map {
    /// Only give estimates for the straight-line scalar arithmetic covered
    /// by the probe. In particular do not treat calls or loops as one op.
    pub fn probe_depth(&self) -> Result<u32> {
        if self.output != ("real", 1) || self.inputs.iter().any(|(_, kind, _)| *kind != "real") {
            return Err(format!(
                "map {} requires a scalar real result and real inputs",
                self.family
            )
            .into());
        }
        if !self.profile.simple {
            return Err(format!(
                "map {} is outside the probe arithmetic vocabulary",
                self.family
            )
            .into());
        }
        let ops = self.profile.mul + self.profile.add;
        // One dependent multiply and add form one calibration point.
        if !(1..=256).contains(&ops) {
            return Err(format!("map {} outside arithmetic range", self.family).into());
        }
        Ok(ops.div_ceil(2) as u32)
    }
}
