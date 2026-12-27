// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Whole-batch calibration points chosen before observing the rollout.

use std::{fmt, str::FromStr};

#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Plan {
    pub(crate) worlds: u32,
    pub(crate) steps: u32,
    seed: u32,
    samples: u32,
}

const HEADER: &str = "worlds\tsteps\tseed\tsamples";

impl Plan {
    pub(crate) fn new(
        worlds: u32,
        steps: u32,
        seed: u32,
        samples: u32,
    ) -> Result<Self, &'static str> {
        if worlds == 0 || !(1..=32).contains(&samples) || samples > steps {
            return Err("sample 1 to 32 distinct intervals from a nonempty rollout");
        }
        Ok(Self {
            worlds,
            steps,
            seed,
            samples,
        })
    }

    /// Take the midpoint of each equal-duration stratum. Preserve all lanes,
    /// including resets, failures and the original lane order within a warp.
    pub(crate) fn indices(&self) -> impl Iterator<Item = u32> {
        (0..self.samples).map(|i| {
            (u64::from(2 * i + 1) * u64::from(self.steps) / u64::from(2 * self.samples)) as u32
        })
    }

    pub(crate) fn name(&self, step: u32) -> String {
        format!("seed-{}-interval-{step:03}", self.seed)
    }
}

impl fmt::Display for Plan {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self {
            worlds,
            steps,
            seed,
            samples,
        } = self;
        writeln!(f, "{HEADER}\n{worlds}\t{steps}\t{seed}\t{samples}")
    }
}

impl FromStr for Plan {
    type Err = &'static str;
    fn from_str(data: &str) -> Result<Self, Self::Err> {
        let err = "malformed rollout sampling plan";
        let mut lines = data.lines();
        if lines.next() != Some(HEADER) {
            return Err(err);
        }
        let mut fields = lines.next().ok_or(err)?.split('\t');
        let mut number = || fields.next().ok_or(err)?.parse::<u32>().map_err(|_| err);
        let plan = Self::new(number()?, number()?, number()?, number()?)?;
        if fields.next().is_some() || lines.next().is_some() {
            return Err(err);
        }
        Ok(plan)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stratified_without_sampling_an_interval_twice() {
        for steps in [1, 2, 23, 24, 144, u32::MAX] {
            for n in 1..=32.min(steps) {
                let plan = Plan::new(4096, steps, 991, n).unwrap();
                let sample = plan.indices().collect::<Vec<_>>();
                assert_eq!(sample.len(), n as usize);
                assert!(sample.windows(2).all(|w| w[0] < w[1]));
                assert!(sample.last().unwrap() < &steps);
                assert_eq!(plan.to_string().parse(), Ok(plan));
            }
        }
        let plan = Plan::new(1, 144, 991, 6).unwrap();
        assert!(plan.indices().eq([12, 36, 60, 84, 108, 132]));
        assert_eq!(plan.name(12), "seed-991-interval-012");
    }

    #[test]
    fn invalid_or_ambiguous_plans_fail_closed() {
        for row in [
            "1\t0\t0\t1",
            "1\t1\t0\t0",
            "1\t3\t4\t4",
            "0\t2\t0\t1",
            "1\t45\t1\t33",
            "1\t9\t1\t2\t3",
            "1\t3\t0\t2\n1\t3\t0\t1",
        ] {
            assert!(format!("{HEADER}\n{row}").parse::<Plan>().is_err());
        }
    }
}
