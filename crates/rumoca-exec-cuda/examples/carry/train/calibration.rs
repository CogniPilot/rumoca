// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind and measure a complete update outside the timed loop.
use super::tape::Replay;
use super::{Args, CudaDriver, GOALS, H, LIVE_GOALS, MAX_WORLDS, Result, ReverseLaunch, SliceId};
use crate::{
    training_cost::{Measurement, SAMPLE, read_recompute, record_recompute},
    training_host,
    training_plan::ExecutionPlan,
    training_residency::Meter,
};
use std::{collections::BTreeMap, fs, io::Write, time::Duration};

// Older profiles sampled after the learner had dropped its five executable
// graphs. Keep those observations usable offline, separate from live graphs.
const RESIDENCY: &str = "fit-graphs-v1:";

fn check_deployment(recorded: &str, expected: &str) -> Result<()> {
    let id = recorded.strip_prefix(RESIDENCY).ok_or(
        "carry plan lacks live graph memory measurements. Record new probes and regenerate the plan"
    )?;
    if id != expected {
        return Err("execution plan deployment mismatch".into());
    }
    Ok(())
}

impl SliceId {
    fn record(self, schedule: &mut BTreeMap<String, u64>) {
        schedule.insert("input_slice_width".into(), self.width.into());
        schedule.insert("input_slice_lt".into(), self.version as u64);
        for (i, v) in self.config.into_iter().enumerate() {
            schedule.insert(format!("input_slice_config_{i}"), v.into());
        }
    }

    fn read(choices: &mut BTreeMap<String, u64>) -> Result<Option<Self>> {
        let Some(width) = choices.remove("input_slice_width") else {
            return Ok(None);
        };
        let width = u32::try_from(width)?;
        let version = usize::try_from(
            choices
                .remove("input_slice_lt")
                .ok_or("missing input slice cuBLASLt version")?,
        )?;
        let mut config = [0u32; 9];
        for (i, v) in config.iter_mut().enumerate() {
            *v = u32::try_from(
                choices
                    .remove(&format!("input_slice_config_{i}"))
                    .ok_or("incomplete input slice algorithm")?,
            )?;
        }
        let id = Self {
            width,
            version,
            config,
        };
        Ok(Some(id.validate(GOALS, LIVE_GOALS)?))
    }
}

pub(super) struct Recording {
    meter: Meter,
    deployment: String,
    schedule: BTreeMap<String, u64>,
    samples: u32,
}

impl Recording {
    pub(super) fn start(driver: &CudaDriver, args: &Args) -> Result<Option<Self>> {
        if args.execution_plan.is_some() {
            return Ok(None);
        }
        let Some(deployment) = args.execution_id.as_ref() else {
            return Ok(None);
        };
        let count = args.probe_updates.ok_or("missing probe count")?;
        let physics = args.physics_id.as_ref().ok_or("missing physics identity")?;
        // Discard the first update. Every timed pair then has five collector steps.
        if count < 3 || count % 2 == 0 || args.preview_worlds != 0 {
            return Err("expected a headless probe with an odd number of updates >= 3".into());
        }
        let mut schedule = BTreeMap::from([(format!("physics_{physics}"), 1)]);
        schedule.insert(
            "task_worlds_per_block".into(),
            args.task_worlds_per_block.into(),
        );
        if args.mapped_replay {
            schedule.insert(
                training_host::STRIDE.into(),
                Replay::mapped_stride(args.updates)?,
            );
        }
        if args.cache_products {
            schedule.insert("cache_products".into(), 1);
        }
        record_recompute(&mut schedule, args.recompute_mask);
        if !args.serial_sampling {
            schedule.insert("prefetch_samples".into(), 1);
        }
        if let Some(span) = args.checkpoint_span {
            schedule.insert("span".into(), span.into());
            schedule.insert(
                "max_blocks_per_sm".into(),
                args.checkpoint_blocks_per_sm.into(),
            );
        }
        let mut meter = Meter::default();
        meter.observe(driver, 0, usize::MAX)?;
        Ok(Some(Self {
            meter,
            deployment: format!("{RESIDENCY}{deployment}"),
            schedule,
            samples: count - 1,
        }))
    }

    pub(super) fn observe(&mut self, driver: &CudaDriver) -> Result<()> {
        self.meter.observe(driver, 0, usize::MAX)
    }

    pub(super) fn finish(
        &mut self,
        driver: &CudaDriver,
        args: &Args,
        warmed: Duration,
        slice: Option<SliceId>,
    ) -> Result<()> {
        self.observe(driver)?;
        if let Some(id) = slice {
            id.record(&mut self.schedule);
        }
        let measurement = Measurement {
            deployment: self.deployment.clone(),
            horizon: H,
            worlds: args.worlds,
            elapsed_ns: (warmed.as_nanos() / u128::from(self.samples)).try_into()?,
            resident_bytes: self.meter.peak().try_into()?,
            memory_basis: self.meter.basis(),
            schedule: self.schedule.clone(),
        };
        fs::File::create_new(args.output.join(SAMPLE))?
            .write_all(toml::to_string(&measurement)?.as_bytes())?;
        Ok(())
    }
}

type CarryPlan = ExecutionPlan<BTreeMap<String, u64>>;

struct Launch {
    worlds: u32,
    block: u32,
    span: Option<u32>,
    limit: u32,
    serial_sampling: bool,
    replay_stride: Option<u64>,
    cache_products: bool,
    recompute_mask: u64,
    slice: Option<SliceId>,
}

impl Launch {
    fn placement(&self, allowed: bool, updates: u32) -> Result<bool> {
        let Some(stride) = self.replay_stride else {
            return Ok(false);
        };
        if !allowed {
            return Err("host-backed execution plan requires --mapped-replay".into());
        }
        if stride != Replay::mapped_stride(updates)? {
            return Err("replay stride differs from the requested training length".into());
        }
        Ok(true)
    }

    fn checked(plan: &CarryPlan, physics: &str) -> Result<Self> {
        plan.check_cost()?;
        let mut choices = plan.selected.schedule.clone();
        if choices.remove(&format!("physics_{physics}")) != Some(1) {
            return Err("provide the physics cubin selected by the schedule".into());
        }
        let block = choices
            .remove("task_worlds_per_block")
            .ok_or("missing task block")?;
        // Existing measurements with no prefetch key use synchronous draws.
        let serial_sampling = match choices.remove("prefetch_samples") {
            None => true,
            Some(1) => false,
            _ => return Err("invalid carry prefetch setting".into()),
        };
        let replay_stride = choices.remove(training_host::STRIDE);
        if let Some(stride) = replay_stride {
            let bytes = training_host::allocation(stride, plan.selected.worlds.try_into()?)
                .ok_or("invalid host replay allocation")?;
            if bytes > plan.host_budget_bytes.unwrap_or_default() {
                return Err("replay exceeds the execution plan host budget".into());
            }
        }
        let cache_products = match choices.remove("cache_products") {
            None => false,
            Some(1) => true,
            _ => return Err("invalid actor product cache setting".into()),
        };
        let slice = SliceId::read(&mut choices)?;
        let recompute_mask = read_recompute(&mut choices, cache_products)?;
        let span = choices.remove("span");
        let limit = choices.remove("max_blocks_per_sm");
        if plan.horizon != H as usize
            || !(1..=MAX_WORLDS as usize).contains(&plan.selected.worlds)
            || !(1..=32).contains(&block)
            || !choices.is_empty()
            || span.is_some() != limit.is_some()
            || span.is_some_and(|v| v > 4)
        {
            return Err("invalid carry schedule".into());
        }
        let span = span.map(u32::try_from).transpose()?;
        let limit = u32::try_from(limit.unwrap_or_default())?;
        ReverseLaunch::new(span.map(|v| v as usize), limit)?;
        Ok(Self {
            worlds: plan.selected.worlds.try_into()?,
            block: block.try_into()?,
            span,
            limit,
            serial_sampling,
            replay_stride,
            cache_products,
            recompute_mask,
            slice,
        })
    }
}

pub(super) struct Budget {
    meter: Meter,
    budget: usize,
    pub(super) slice: Option<SliceId>,
}

impl Budget {
    pub(super) fn apply(driver: &CudaDriver, args: &mut Args) -> Result<Option<Self>> {
        let Some(path) = &args.execution_plan else {
            return Ok(None);
        };
        let id = args.execution_id.as_deref().ok_or("missing deployment")?;
        let plan = CarryPlan::read_checked(path, |recorded| check_deployment(recorded, id))?;
        let launch = Launch::checked(&plan, args.physics_id.as_deref().ok_or("missing physics")?)?;
        args.mapped_replay = launch.placement(args.mapped_replay, args.updates)?;
        let mut meter = Meter::with_basis(plan.memory_basis);
        meter.observe(driver, plan.required_bytes()?, plan.budget_bytes)?;
        args.worlds = launch.worlds;
        args.serial_sampling = launch.serial_sampling;
        args.cache_products = launch.cache_products;
        args.recompute_mask = launch.recompute_mask;
        args.task_worlds_per_block = launch.block;
        args.checkpoint_span = launch.span;
        args.checkpoint_blocks_per_sm = launch.limit;
        let (ns, bytes) = plan.forecast();
        println!(
            "Execution plan for {} worlds, {} task rows per block, predicted {ns} ns/update and {bytes} resident bytes",
            launch.worlds, launch.block
        );
        Ok(Some(Self {
            meter,
            budget: plan.budget_bytes,
            slice: launch.slice,
        }))
    }

    pub(super) fn verify(&mut self, driver: &CudaDriver) -> Result<()> {
        self.meter.observe(driver, 0, self.budget)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn plans_preserve_the_full_layer_mask_without_signed_truncation() -> Result<()> {
        for mask in [1, 33, 1 << 63, u64::MAX] {
            let mut map = BTreeMap::new();
            record_recompute(&mut map, mask);
            let mut decoded = toml::from_str(&toml::to_string(&map)?)?;
            assert_eq!(read_recompute(&mut decoded, true)?, mask);
            assert!(decoded.is_empty());
            assert!(read_recompute(&mut map, false).is_err());
        }
        let mut map = BTreeMap::from([("recompute_low".into(), 1)]);
        assert!(read_recompute(&mut map, true).is_err());
        for (lo, hi) in [(0, 0), (1 << 32, 0), (0, 1 << 32)] {
            let mut map =
                BTreeMap::from([("recompute_low".into(), lo), ("recompute_high".into(), hi)]);
            assert!(read_recompute(&mut map, true).is_err());
        }
        Ok(())
    }

    const PLAN: &str = r#"
deployment = "workload"
horizon = 64
budget_bytes = 5000
[selected]
worlds = 1536
[selected.cost]
elapsed_ns = 100
resident_bytes = 4500
allowance_bytes = 500
[selected.schedule]
physics_model = 1
task_worlds_per_block = 16
"#;

    #[test]
    fn plans_require_both_live_graph_measurements_and_the_right_deployment() -> Result<()> {
        let current = format!("{RESIDENCY}workload");
        check_deployment(&current, "workload")?;
        assert!(check_deployment(&current, "different").is_err());
        let legacy = check_deployment("workload", "workload").unwrap_err();
        assert!(legacy.to_string().contains("live graph memory"));
        Ok(())
    }

    #[test]
    fn selected_module_owns_its_schedule_and_supports_overrides() -> Result<()> {
        let mut p: CarryPlan = toml::from_str(PLAN)?;
        let launch = Launch::checked(&p, "model")?;
        assert_eq!((launch.worlds, launch.block, launch.span), (1536, 16, None));
        assert!(Launch::checked(&p, "different").is_err());
        assert!(launch.serial_sampling);
        assert!(!launch.cache_products);
        p.selected.schedule.insert("cache_products".into(), 2);
        assert!(Launch::checked(&p, "model").is_err());
        p.selected.schedule.insert("cache_products".into(), 1);
        assert!(Launch::checked(&p, "model")?.cache_products);
        p.selected.schedule.insert("prefetch_samples".into(), 2);
        assert!(Launch::checked(&p, "model").is_err());
        p.selected.schedule.insert("prefetch_samples".into(), 1);
        assert!(!Launch::checked(&p, "model")?.serial_sampling);
        p.selected.schedule.insert("span".into(), 4);
        assert!(Launch::checked(&p, "model").is_err());
        p.selected.schedule.insert("max_blocks_per_sm".into(), 6);
        let launch = Launch::checked(&p, "model")?;
        assert_eq!((launch.span, launch.limit), (Some(4), 6));
        p.selected.schedule.insert("span".into(), 0);
        assert!(Launch::checked(&p, "model").is_err());
        Ok(())
    }

    #[test]
    fn device_replay_is_default_and_placement_is_explicit() -> Result<()> {
        let mut p: CarryPlan = toml::from_str(PLAN)?;
        let device = Launch::checked(&p, "model")?;
        assert!(!device.placement(false, 600)?);
        assert!(!device.placement(true, 600)?);
        let stride = Replay::mapped_stride(600)?;
        p.selected
            .schedule
            .insert(training_host::STRIDE.into(), stride);
        let bytes = stride * u64::try_from(p.selected.worlds)?;
        assert!(Launch::checked(&p, "model").is_err());
        p.host_budget_bytes = Some(bytes - 1);
        assert!(Launch::checked(&p, "model").is_err());
        p.host_budget_bytes = Some(bytes);
        let mapped = Launch::checked(&p, "model")?;
        assert!(mapped.placement(true, 600)?);
        assert!(mapped.placement(false, 600).is_err());
        assert!(mapped.placement(true, 100).is_err());
        p.selected.schedule.insert(training_host::STRIDE.into(), 0);
        assert!(Launch::checked(&p, "model").is_err());
        Ok(())
    }

    #[test]
    fn replay_uses_only_the_recorded_unsplit_descriptor() -> Result<()> {
        let mut p: CarryPlan = toml::from_str(PLAN)?;
        assert_eq!(Launch::checked(&p, "model")?.slice, None);
        let id = SliceId {
            width: 54,
            version: 130000,
            config: [23, 20, 1, 0, 0, 0, 15, 0, 0],
        };
        id.record(&mut p.selected.schedule);
        assert_eq!(Launch::checked(&p, "model")?.slice, Some(id));
        for key in ["width", "lt", "config_0", "config_8"] {
            let field = format!("input_slice_{key}");
            p.selected.schedule.remove(&field);
            assert!(Launch::checked(&p, "model").is_err());
            id.record(&mut p.selected.schedule);
        }
        for (key, value) in [
            ("width", 50),
            ("width", 55),
            ("width", 786),
            ("lt", 13000),
            ("config_2", 2),
            ("config_3", 2),
            ("config_8", 65536),
        ] {
            p.selected
                .schedule
                .insert(format!("input_slice_{key}"), value);
            assert!(Launch::checked(&p, "model").is_err());
            id.record(&mut p.selected.schedule);
        }
        Ok(())
    }

    #[test]
    fn plans_check_device_offsets_independently_of_preview_capacity() -> Result<()> {
        let mut plan: CarryPlan = toml::from_str(PLAN)?;
        for worlds in [4097, 8192, MAX_WORLDS] {
            plan.selected.worlds = worlds as usize;
            assert_eq!(Launch::checked(&plan, "model")?.worlds, worlds);
        }
        plan.selected.worlds += 1;
        assert!(Launch::checked(&plan, "model").is_err());
        Ok(())
    }

    #[test]
    fn reject_incompatible_or_oversized_plans() -> Result<()> {
        for (old, new) in [
            ("5000", "4999"),
            ("1536", "0"),
            ("64", "32"),
            ("16", "0"),
            ("16", "33"),
            ("physics_model = 1", "physics_model = 2"),
        ] {
            let p: CarryPlan = toml::from_str(&PLAN.replace(old, new))?;
            assert!(Launch::checked(&p, "model").is_err(), "{old} to {new}");
        }
        let p: CarryPlan = toml::from_str(&format!("{PLAN}\nunknown=1"))?;
        assert!(Launch::checked(&p, "model").is_err());
        Ok(())
    }
}
