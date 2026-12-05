//! Rule B's class term (`rumoca_msl_quality::class_cost`): each shard's runner
//! class, read from the merged reference, and the same-run flushed control a
//! re-measured Sim stage is judged by on a class that charges for subnormal
//! arithmetic.

use super::*;
use rumoca_msl_quality::class_cost::{
    Control, PlainRun, RunnerClass, SimVerdict, class_slowdown, judge_sim,
};

/// Each shard's runner class: the merged reference's `runner_by_shard`, which
/// the merge takes from each shard's own timings. A shard that recorded none
/// has no class, and its models are judged on the plain budget alone.
#[derive(Debug, Default)]
pub(in super::super) struct ShardRunners(BTreeMap<u32, RunnerClass>);

/// A model's plain Sim run, as its worker recorded it.
fn plain_run(result: &MslModelResult, run_seconds: f64) -> PlainRun {
    PlainRun {
        run_seconds,
        steps: result
            .sim_settings
            .as_ref()
            .map_or(0, |settings| settings.steps),
    }
}

impl ShardRunners {
    /// The runner classes of a merged `reference`.
    pub(super) fn read(reference: &serde_json::Value) -> io::Result<Self> {
        let Some(runners) = reference.get("runner_by_shard") else {
            return Ok(Self::default());
        };
        let by_name: BTreeMap<String, RunnerClass> = serde_json::from_value(runners.clone())
            .map_err(|error| io::Error::other(format!("runner_by_shard: {error}")))?;
        by_name
            .into_iter()
            .map(|(shard, runner)| {
                shard
                    .parse::<u32>()
                    .map(|shard| (shard, runner))
                    .map_err(|error| {
                        io::Error::other(format!("runner_by_shard {shard:?}: {error}"))
                    })
            })
            .collect::<io::Result<_>>()
            .map(Self)
    }

    fn runner(&self, shard: Option<u32>) -> Option<&RunnerClass> {
        shard.and_then(|shard| self.0.get(&shard))
    }

    /// Judge a re-measured Sim stage of `run_seconds` against its plain
    /// `budget` on `shard`'s class, with the re-measurement's `control`.
    pub(super) fn judge_sim(
        &self,
        shard: Option<u32>,
        result: &MslModelResult,
        (run_seconds, budget): (f64, f64),
        speed: f64,
        control: Option<Control<'_>>,
    ) -> SimVerdict {
        judge_sim(
            plain_run(result, run_seconds),
            speed,
            budget,
            self.runner(shard),
            control,
        )
    }

    /// The factor `shard`'s class slowed `result`'s Sim stage by, when the
    /// re-measurement's control holds: certification then reads the stage on
    /// its charge-free time, as the stage was judged.
    pub(super) fn class_slowdown(
        &self,
        shard: Option<u32>,
        result: &MslModelResult,
        remeasured: Option<&Remeasurement>,
    ) -> Option<f64> {
        let remeasured = remeasured.filter(|remeasured| remeasured.stage == "Sim")?;
        class_slowdown(
            plain_run(result, result.sim_run_seconds?),
            self.runner(shard),
            remeasured.control.as_ref(),
        )
    }
}
