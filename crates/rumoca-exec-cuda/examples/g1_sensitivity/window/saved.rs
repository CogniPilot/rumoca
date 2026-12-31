// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind immutable per-decision physics records before capturing the graph.
//! Rebuilt actions only need one scratch record in the reverse sweep.

mod calibration;
mod execution;
pub(super) mod validation;

use super::{Result, Window};
use crate::g1_plant::{
    INPUT, OBSERVATION, OUTPUT, Observation,
    checkpoint::{Checkpoint, ReverseLaunch, TICK_WORDS},
};
use crate::g1_sensitivity::cycle::PHASES;
use calibration::Costs;
pub(super) use calibration::Recording;
use rumoca_exec_cuda::CUdeviceptr as Ptr;
use rumoca_phase_schedule::sequence::retention::AuxiliaryPrefix;
use std::{ffi::OsString, iter::Peekable, num::NonZeroUsize, path::PathBuf};
use validation::Forecast;

fn bytes(mib: u32) -> Result<usize> {
    usize::try_from(mib)?
        .checked_mul(1 << 20)
        .ok_or_else(|| "checkpoint budget overflow".into())
}

// One contiguous device allocation holds all records followed by their
// pointer slots. Every SavedStep array begins on a 16-byte boundary.
struct Layout {
    input: usize,
    output: usize,
    motion: usize,
    status: usize,
    phases: usize,
    stride: usize,
}

impl Layout {
    fn new(worlds: usize, ticks: usize) -> Result<Self> {
        let mut offset = 0_usize;
        let mut field = |words: usize| -> Result<usize> {
            let begin = offset;
            offset = words
                .checked_mul(worlds)
                .and_then(|w| w.checked_mul(4))
                .and_then(|b| b.checked_add(offset))
                .ok_or("checkpoint offset overflow")?;
            Ok(begin)
        };
        field(
            ticks
                .checked_mul(TICK_WORDS)
                .ok_or("checkpoint size overflow")?,
        )?;
        Ok(Self {
            input: field(INPUT)?,
            output: field(OUTPUT)?,
            motion: field(OBSERVATION)?,
            status: field(1)?,
            phases: field(PHASES)?,
            stride: offset
                .checked_next_multiple_of(16)
                .ok_or("checkpoint alignment overflow")?,
        })
    }

    fn capacity(&self, horizon: usize, bytes: usize) -> Result<(usize, usize)> {
        let cost = self
            .stride
            .checked_add(size_of::<Ptr>())
            .ok_or("checkpoint slot overflow")?;
        let count = horizon.min(bytes / cost);
        Ok((count, count * cost))
    }
}

#[derive(Default)]
pub(super) struct Request {
    budget: usize,
    slopes: usize,
    launch: ReverseLaunch,
    profile: Option<(PathBuf, String)>,
    interpolate_slopes: bool,
    plan: Option<execution::Plan>,
}

impl Request {
    pub(super) fn read(
        args: &mut Peekable<impl Iterator<Item = OsString>>,
    ) -> Result<(Self, Option<Recording>)> {
        if args.next_if(|s| s == "--execution-plan").is_some() {
            let path = PathBuf::from(args.next().ok_or("missing execution plan")?);
            let id = args
                .next()
                .ok_or("missing deployment")?
                .into_string()
                .map_err(|_| "invalid deployment")?;
            let plan = execution::Plan::read(&path, &id)?;
            let record = Recording::planned(id, &plan)?;
            return Ok((
                Self {
                    plan: Some(plan),
                    ..Self::default()
                },
                Some(record),
            ));
        }
        if args.next_if(|s| s == "--checkpoint-mib").is_none() {
            return Ok((Self::default(), None));
        }
        let mib = args
            .next()
            .ok_or("missing checkpoint budget")?
            .to_string_lossy()
            .parse::<u32>()?;
        let slopes = if args.next_if(|s| s == "--slope-mib").is_some() {
            args.next()
                .ok_or("missing policy reservation")?
                .to_string_lossy()
                .parse::<u32>()?
        } else {
            0
        };
        let span = if args.next_if(|s| s == "--checkpoint-span").is_some() {
            Some(
                args.next()
                    .ok_or("missing checkpoint span")?
                    .to_string_lossy()
                    .parse::<usize>()?,
            )
        } else {
            None
        };
        let limit = if args
            .next_if(|s| s == "--checkpoint-blocks-per-sm")
            .is_some()
        {
            args.next()
                .ok_or("missing reverse occupancy limit")?
                .to_string_lossy()
                .parse::<u32>()?
        } else {
            0
        };
        let launch = ReverseLaunch::new(span, limit)?;
        let profile = if args.next_if(|s| s == "--checkpoint-profile").is_some() {
            let path = args.next().ok_or("missing checkpoint profile")?;
            let id = args.next().ok_or("missing checkpoint deployment")?;
            Some((
                path.into(),
                id.into_string()
                    .map_err(|_| "invalid checkpoint deployment")?,
            ))
        } else {
            None
        };
        let interpolate_slopes =
            profile.is_some() && args.next_if(|s| s == "--interpolate-slopes").is_some();
        let recording =
            if profile.is_none() && args.next_if(|s| s == "--measure-checkpoints").is_some() {
                let deployment = args
                    .next()
                    .ok_or("missing deployment")?
                    .into_string()
                    .map_err(|_| "invalid deployment")?;
                Some(Recording::new(deployment, slopes, launch))
            } else {
                None
            };
        Ok((
            Self {
                budget: bytes(mib)?,
                slopes: bytes(slopes)?,
                launch,
                profile,
                interpolate_slopes,
                plan: None,
            },
            recording,
        ))
    }

    // Precision is known only after constructing the policy.
    pub(super) fn bind(mut self, w: &mut Window<'_>) -> Result<()> {
        if let Some(plan) = self.plan.take() {
            plan.bind(&mut self, w)?;
        }
        let profile = self
            .profile
            .map(|(path, id)| {
                calibration::load(&path, &id, w.rebuild_actions()).map(|costs| (id, costs))
            })
            .transpose()?;
        let tape = if self.interpolate_slopes
            && let Some(policy) = &w.policy
        {
            NonZeroUsize::new(policy.actor.slope_record_bytes()?).map(|record_bytes| {
                AuxiliaryPrefix {
                    record_bytes,
                    limit: w.stages.len().saturating_sub(1),
                }
            })
        } else {
            None
        };
        let reserved =
            w.retain_checkpoints(self.budget, self.slopes, self.launch, profile, tape)?;
        if let Some(policy) = &mut w.policy {
            policy
                .actor
                .retain_slopes(w.stages.len(), reserved as u64, |bytes| w.pool.bytes(bytes))?;
        }
        Ok(())
    }
}

impl Window<'_> {
    fn retain_checkpoints(
        &mut self,
        budget: usize,
        slopes: usize,
        launch: ReverseLaunch,
        profile: Option<(String, Costs)>,
        tape: Option<AuxiliaryPrefix>,
    ) -> Result<usize> {
        let layout = Layout::new(self.pool.worlds(), self.interval.frames.len())?;
        let horizon = self.stages.len();
        let (_, cost) = layout.capacity(1, usize::MAX)?;
        let (slopes, requested, launch) = if let Some(curve) = profile {
            let Some(forecast) =
                Forecast::select(curve, self.pool.worlds(), horizon, budget, cost, tape)
            else {
                eprintln!("no affordable timing for this shape, using full recomputation");
                return Ok(0);
            };
            let choice = forecast.selected;
            self.update_forecast = Some(forecast);
            (choice.slope_bytes, choice.retained, choice.launch)
        } else {
            (slopes, horizon, launch)
        };
        let available = budget
            .checked_sub(slopes)
            .ok_or("policy reservation exceeds checkpoint budget")?;
        let rebuild = self.rebuild_actions();
        let slots = if rebuild { requested.min(1) } else { requested };
        let (count, bytes) = layout.capacity(slots, available)?;
        eprintln!(
            "checkpoint storage decisions={count}/{horizon} bytes={bytes} budget={budget} slope_reservation={slopes} rebuild={rebuild}"
        );
        if count == 0 {
            if launch.max_blocks_per_sm() != 0 {
                return Err("reverse occupancy limit requires space for a saved record".into());
            }
            return Ok(slopes);
        }
        self.interval.bind_checkpoint_layout(launch)?;
        let observation = self
            .interval
            .observation
            .ok_or("missing window observations")?;
        let records = self.pool.bytes(bytes)?;
        let slots = records + Ptr::try_from(count * layout.stride)?;
        let mut table = Vec::with_capacity(count * size_of::<Ptr>());
        for (i, p) in self.stages.iter_mut().take(count).enumerate() {
            let base = records + Ptr::try_from(i * layout.stride)?;
            // The motor status is read again in the reverse sweep. A later
            // decision must never overwrite it, even when reusing scratch.
            p.status = base + Ptr::try_from(layout.phases)?;
            p.saved = Some(Checkpoint {
                slot: slots + Ptr::try_from(table.len())?,
                input: base + Ptr::try_from(layout.input)?,
                output: base + Ptr::try_from(layout.output)?,
                observation: Some(Observation {
                    value: base + Ptr::try_from(layout.motion)?,
                    ..observation
                }),
                status: base + Ptr::try_from(layout.status)?,
            });
            table.extend_from_slice(&base.to_le_bytes());
        }
        self.pool.driver().copy_bytes_h2d(slots, &table)?;
        if rebuild {
            self.replay_slot = self.stages[0].saved.take();
        }
        Ok(slopes)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn record_areas_are_disjoint_and_aligned() -> Result<()> {
        for n in [1, 3, 1792, 2048, 8192] {
            let l = Layout::new(n, 4)?;
            assert_eq!(l.input, 4 * TICK_WORDS * 4 * n);
            assert_eq!(l.output - l.input, 4 * INPUT * n);
            assert_eq!(l.motion - l.output, 4 * OUTPUT * n);
            assert_eq!(l.status - l.motion, 4 * OBSERVATION * n);
            assert_eq!(l.phases - l.status, 4 * n);
            assert!(l.stride >= l.phases + 4 * PHASES * n);
            assert_eq!(l.stride % 16, 0);
        }
        assert!(Layout::new(usize::MAX, 1).is_err());
        assert!(Layout::new(1, usize::MAX).is_err());
        Ok(())
    }

    #[test]
    fn capacity_charges_pointer_slots_and_caps_at_horizon() -> Result<()> {
        let l = Layout::new(2048, 4)?;
        let cost = l.stride + size_of::<Ptr>();
        assert_eq!(l.capacity(64, cost - 1)?, (0, 0));
        assert_eq!(l.capacity(64, cost)?, (1, cost));
        assert_eq!(l.capacity(64, 1024 << 20)?, (17, 17 * cost));
        assert_eq!(l.capacity(64, usize::MAX)?, (64, 64 * cost));
        Ok(())
    }
}
