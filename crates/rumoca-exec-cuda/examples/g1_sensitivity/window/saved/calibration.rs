// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A single file prices calibrated points. A directory contains independent
//! learner runs. Only completed updates contribute to either input.
use super::{Result, ReverseLaunch, Window, bytes};
use crate::{training_cost, training_residency::Meter};
use rumoca_exec_cuda::CudaDriver;
use rumoca_phase_schedule::sequence::retention::Portfolio;
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, fs, io::Write, path::Path};

const SAMPLE: &str = "checkpoint.toml";
pub(super) type Costs = Portfolio<ReverseLaunch>;
type Row = (usize, usize, usize, ReverseLaunch, usize, u64);

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct Measurement {
    worlds: usize,
    horizon: usize,
    retained: usize,
    #[serde(default)]
    rebuild: bool,
    #[serde(default)]
    slope_mib: u32,
    span: Option<usize>,
    #[serde(default)]
    max_blocks_per_sm: u32,
    elapsed_ns: u64,
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct Calibration {
    deployment: String,
    timing: Vec<Measurement>,
}

impl Calibration {
    fn rows(self, id: &str, rebuild: bool) -> Result<Vec<Row>> {
        if self.deployment != id {
            return Err("checkpoint measurements are for a different deployment".into());
        }
        let mut rows = Vec::new();
        for m in self.timing {
            if m.rebuild && m.retained > 1 {
                return Err("recomputed trajectory uses at most one scratch record".into());
            }
            if m.rebuild != rebuild {
                continue;
            }
            let launch = ReverseLaunch::new(m.span, m.max_blocks_per_sm)?;
            if m.retained == 0 && m.max_blocks_per_sm != 0 {
                return Err("replay baseline has no joined launch".into());
            }
            rows.push((
                bytes(m.slope_mib)?,
                m.worlds,
                m.horizon,
                launch,
                m.retained,
                m.elapsed_ns,
            ));
        }
        Ok(rows)
    }

    fn profile(self, id: &str, rebuild: bool) -> Result<Costs> {
        Ok(Portfolio::new(self.rows(id, rebuild)?)?)
    }
}

fn read(path: &Path) -> Result<Calibration> {
    let text = fs::read_to_string(path).map_err(|e| format!("reading {}: {e}", path.display()))?;
    Ok(toml::from_str(&text)?)
}

pub(super) fn load(path: &Path, id: &str, rebuild: bool) -> Result<Costs> {
    if !path.is_dir() {
        return read(path)?.profile(id, rebuild);
    }
    let mut runs = Vec::new();
    for entry in fs::read_dir(path)? {
        let entry = entry?;
        if !entry.file_type()?.is_dir() {
            return Err(format!("expected a run directory at {}", entry.path().display()).into());
        }
        runs.push(entry.path().join(SAMPLE));
    }
    runs.sort();
    let mut trials = Vec::with_capacity(runs.len());
    for run in runs {
        let input = read(&run)?;
        if input.timing.len() != 1 {
            return Err(format!("expected one timing at {}", run.display()).into());
        }
        trials.extend(input.rows(id, rebuild)?);
    }
    eprintln!(
        "checkpoint calibration from {} completed runs",
        trials.len()
    );
    Ok(Portfolio::from_trials(trials)?)
}

pub(in crate::g1_sensitivity::window) struct Recording {
    deployment: String,
    slope_mib: u32,
    launch: ReverseLaunch,
    forecast: Option<(u64, usize)>,
    required_bytes: usize,
    budget_bytes: usize,
    memory: Meter,
}

impl Recording {
    pub(super) fn new(deployment: String, slope_mib: u32, launch: ReverseLaunch) -> Self {
        Self {
            deployment,
            slope_mib,
            launch,
            forecast: None,
            required_bytes: 0,
            budget_bytes: usize::MAX,
            memory: Meter::default(),
        }
    }

    pub(super) fn planned(deployment: String, plan: &super::execution::Plan) -> Result<Self> {
        let mut r = Self::new(deployment, 0, plan.launch()?);
        r.forecast = Some(plan.forecast());
        r.memory = Meter::with_basis(plan.memory_basis);
        r.required_bytes = plan.required_bytes()?;
        r.budget_bytes = plan.budget_bytes;
        Ok(r)
    }

    pub(in crate::g1_sensitivity::window) fn observe_memory(
        &mut self,
        driver: &CudaDriver,
    ) -> Result<()> {
        self.memory
            .observe(driver, self.required_bytes, self.budget_bytes)
    }

    fn execution(&self, w: &Window<'_>, trial: &Measurement) -> Result<training_cost::Measurement> {
        let actor = &w.policy.as_ref().ok_or("missing training policy")?.actor;
        let slopes = (1..trial.horizon)
            .take_while(|&i| actor.retained(i))
            .count();
        let mut schedule = BTreeMap::from([
            ("rebuild".into(), u64::from(trial.rebuild)),
            ("retained".into(), trial.retained.try_into()?),
            ("slopes".into(), slopes.try_into()?),
            ("max_blocks_per_sm".into(), trial.max_blocks_per_sm.into()),
        ]);
        if let Some(span) = trial.span {
            schedule.insert("span".into(), span.try_into()?);
        }
        Ok(training_cost::Measurement {
            deployment: self.deployment.clone(),
            horizon: trial.horizon.try_into()?,
            worlds: trial.worlds.try_into()?,
            elapsed_ns: trial.elapsed_ns,
            resident_bytes: self.memory.peak().try_into()?,
            memory_basis: self.memory.basis(),
            schedule,
        })
    }

    pub(in crate::g1_sensitivity::window) fn write(
        self,
        out: &Path,
        w: &Window<'_>,
        elapsed_ns: u64,
    ) -> Result<()> {
        let retained = usize::from(w.replay_slot.is_some())
            + w.stages
                .iter()
                .take_while(|stage| stage.saved.is_some())
                .count();
        let launch = if retained == 0 {
            ReverseLaunch::default()
        } else {
            self.launch
        };
        let sample = Calibration {
            deployment: self.deployment.clone(),
            timing: vec![Measurement {
                worlds: w.pool.worlds(),
                horizon: w.stages.len(),
                retained,
                rebuild: w.rebuild_actions(),
                slope_mib: self.slope_mib,
                span: launch.span(),
                max_blocks_per_sm: launch.max_blocks_per_sm(),
                elapsed_ns,
            }],
        };
        let execution = self.execution(w, &sample.timing[0])?;
        fs::File::create_new(out.join(training_cost::SAMPLE))?
            .write_all(toml::to_string(&execution)?.as_bytes())?;
        if let Some((ns, bytes)) = self.forecast {
            eprintln!(
                "execution validation predicted_ns={ns} observed_ns={elapsed_ns} predicted_bytes={bytes} observed_bytes={}",
                self.memory.peak()
            );
            return Ok(());
        }
        let text = toml::to_string(&sample)?;
        fs::File::create_new(out.join(SAMPLE))?.write_all(text.as_bytes())?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_use_matching_measurements() -> Result<()> {
        let input = r#"
deployment = "test"
timing = [
    {worlds=8, horizon=4, retained=0, elapsed_ns=300},
    {worlds=8, horizon=4, retained=4, span=2, elapsed_ns=200},
    {worlds=8, horizon=4, retained=4, span=4, elapsed_ns=240},
]
"#;
        let parse = |id| -> Result<_> { toml::from_str::<Calibration>(input)?.profile(id, false) };
        assert!(parse("other").is_err());
        let curve = parse("test")?;
        let (_, span, plan) = curve.select(8, 4, 2, 1).unwrap();
        assert_eq!(span.span(), Some(2));
        assert_eq!(plan.duration_ns(), 250);
        assert_eq!(curve.select(32, 4, 2, 1), None);
        Ok(())
    }

    #[test]
    fn joined_occupancy_alternatives_keep_distinct_cost_curves() -> Result<()> {
        let input = r#"
deployment = "test"
timing = [
    {worlds=8, horizon=4, retained=0, elapsed_ns=300},
    {worlds=8, horizon=4, retained=4, span=4, elapsed_ns=200},
    {worlds=8, horizon=4, retained=4, span=4, max_blocks_per_sm=7, elapsed_ns=160},
    {worlds=8, horizon=4, retained=4, span=4, max_blocks_per_sm=4, elapsed_ns=260},
]
"#;
        let parse =
            |s: &str| -> Result<_> { toml::from_str::<Calibration>(s)?.profile("test", false) };
        let curve = parse(input)?;
        let (_, launch, prefix) = curve.select(8, 4, 2, 1).unwrap();
        assert_eq!(launch, ReverseLaunch::new(Some(4), 7)?);
        assert_eq!(prefix.duration_ns(), 230);
        assert!(
            parse(&input.replace("retained=0", "retained=0,span=1,max_blocks_per_sm=4")).is_err()
        );
        assert!(parse(&input.replace("span=4", "span=0")).is_err());
        assert!(parse(&input.replace("max_blocks_per_sm=7", "max_blocks_per_sm=33")).is_err());
        Ok(())
    }

    #[test]
    fn only_reserve_policy_memory_when_it_fits_and_saves_time() -> Result<()> {
        let costs = toml::from_str::<Calibration>(
            r#"
deployment="model"
timing=[
    {worlds=2, horizon=4, retained=0, elapsed_ns=800},
    {worlds=2, horizon=4, retained=4, elapsed_ns=400},
    {worlds=2, horizon=4, retained=0, slope_mib=2, elapsed_ns=650},
    {worlds=2, horizon=4, retained=4, slope_mib=2, elapsed_ns=320}
]
"#,
        )?
        .profile("model", false)?;
        let size = bytes(1)?;
        assert_eq!(costs.select(2, 4, 2 * size, size).unwrap().0, 0);
        let (reserved, _, prefix) = costs.select(2, 4, 6 * size, size).unwrap();
        assert_eq!(reserved, 2 * size);
        assert_eq!(prefix.count(), 4);
        assert_eq!(prefix.duration_ns(), 320);
        Ok(())
    }

    #[test]
    fn price_recomputed_actions_separately_from_saved_trajectories() -> Result<()> {
        let profile = r#"
deployment="test"
timing=[
    {worlds=1, horizon=4, retained=0, elapsed_ns=100},
    {worlds=1, horizon=4, retained=4, elapsed_ns=50},
    {worlds=1, horizon=4, rebuild=true, retained=0, elapsed_ns=350},
    {worlds=1, horizon=4, rebuild=true, retained=1, span=3, elapsed_ns=250},
]
"#;
        let parse =
            |s: &str| -> Result<_> { toml::from_str::<Calibration>(s)?.profile("test", true) };
        let curve = parse(profile)?;
        assert_eq!(curve.select(1, 4, 0, 1).unwrap().2.duration_ns(), 350);
        let (_, width, plan) = curve.select(1, 4, 8, 1).unwrap();
        assert_eq!(
            (width.span(), plan.count(), plan.duration_ns()),
            (Some(3), 1, 250)
        );
        assert!(parse(&profile.replace("retained=1", "retained=3")).is_err());
        assert!(parse(&profile.replace("rebuild=true", "rebuild=false")).is_err());
        Ok(())
    }

    #[test]
    fn reject_partial_or_mixed_calibrations() -> Result<()> {
        let here = std::env::temp_dir().join(format!("rmc-checkpoints-{}", std::process::id()));
        fs::create_dir(&here)?;
        let make = |run: usize, id: &str, ns: u64| -> Result<()> {
            let path = here.join(run.to_string());
            fs::create_dir(&path)?;
            let sample = Calibration {
                deployment: id.into(),
                timing: vec![Measurement {
                    worlds: 8,
                    horizon: 64,
                    retained: 0,
                    rebuild: false,
                    slope_mib: 0,
                    span: None,
                    max_blocks_per_sm: 0,
                    elapsed_ns: ns,
                }],
            };
            fs::write(path.join(SAMPLE), toml::to_string(&sample)?)?;
            Ok(())
        };
        assert!(load(&here, "A", false).is_err());
        make(1, "A", 110)?;
        make(2, "A", 200)?;
        make(3, "A", 111)?;
        let fitted = load(&here, "A", false)?;
        assert_eq!(fitted.select(8, 64, 0, 1).unwrap().2.duration_ns(), 111);
        assert_eq!(fitted.select(4, 64, 0, 1), None);
        make(4, "B", 99)?;
        assert!(load(&here, "A", false).is_err());
        fs::remove_file(here.join("4").join(SAMPLE))?;
        assert!(load(&here, "A", false).is_err());
        fs::remove_dir_all(here)?;
        Ok(())
    }
}
