// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Only reset lanes carry a reference state. All other state slots are GPU outputs.

use crate::{CUdeviceptr, CudaDriver, Result, Trace, real};

pub(crate) struct Episodes {
    pub worlds: usize,
    pub reset: Vec<i32>,
    starts: Vec<usize>,
}

impl Episodes {
    /// All lanes have independent starting states and reuse the same storage.
    pub(crate) fn initial(worlds: usize) -> Result<Self> {
        if !(1..=8192).contains(&worlds) {
            return Err("expected 1..8192 live walking worlds".into());
        }
        Ok(Self {
            worlds,
            reset: vec![0; worlds],
            starts: (0..worlds).collect(),
        })
    }

    pub(crate) fn new(reset: Vec<i32>) -> Result<Self> {
        // The first physics tick initializes all worlds. Resets only occur
        // between policy decisions, four ticks apart in this walking task.
        let worlds = reset.iter().take_while(|&&r| r == 1).count();
        if worlds == 0 || !reset.len().is_multiple_of(4 * worlds) {
            return Err("expected four physics ticks per decision".into());
        }
        let mut starts = vec![];
        for (sample, &flag) in reset.iter().enumerate() {
            match flag {
                0 => (),
                1 if (sample / worlds).is_multiple_of(4) => starts.push(sample),
                _ => return Err("invalid episode boundary".into()),
            }
        }
        Ok(Self {
            worlds,
            reset,
            starts,
        })
    }

    pub(crate) fn state(
        &self,
        driver: &CudaDriver,
        trace: &Trace,
        name: &str,
        width: usize,
    ) -> Result<CUdeviceptr> {
        let values = trace.reals(name, self.starts.len() * width)?;
        let mut expanded = vec![f32::NAN; self.reset.len() * width];
        for (&index, source) in self.starts.iter().zip(values.chunks_exact(width)) {
            expanded[index * width..(index + 1) * width].copy_from_slice(source);
        }
        real(driver, &expanded)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn resets_are_per_lane_and_only_at_policy_boundaries() {
        let mut flags = vec![0; 16];
        flags[0..2].fill(1);
        flags[9] = 1;
        let episodes = Episodes::new(flags.clone()).unwrap();
        assert_eq!(episodes.worlds, 2);
        assert_eq!(episodes.starts, [0, 1, 9]);
        flags[11] = 1;
        assert!(Episodes::new(flags).is_err());
        assert!(Episodes::new(vec![]).is_err());
    }
}
