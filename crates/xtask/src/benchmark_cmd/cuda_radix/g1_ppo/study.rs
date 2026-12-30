// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Counterbalanced training measurements with separate untimed trajectory checks.

use super::{Engine, Workload, command, hash, worlds};
use crate::benchmark_cmd::training_samples::{
    self, median, number, record,
    study::{interval, mean},
};
use anyhow::{Context, Result, ensure};
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write as _,
    fs::{self, File},
    io::Write,
    path::{Path, PathBuf},
};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(super) struct Study {
    #[command(flatten)]
    workload: Workload,
    /// Existing two-module forward build.
    #[arg(long)]
    rumoca: PathBuf,
    /// Original shared library matching the reference hash.
    #[arg(long)]
    nabla: PathBuf,
    /// Fresh evidence directory. Temporary binary recordings are reduced to hashes.
    #[arg(long)]
    output: PathBuf,
    /// Distinct sampling streams. All runs start from the same initial weights.
    #[arg(
        long,
        value_delimiter = ',',
        default_value = "101,203,307,409,503,607,709,811"
    )]
    seeds: Vec<u32>,
    /// Validate a single seed and write both order blocks without population estimates.
    #[arg(long)]
    smoke: bool,
}

#[derive(Clone, Copy)]
struct Trial {
    worlds: u32,
    seed: u32,
    updates: u32,
    samples: u32,
}

impl Trial {
    fn transitions(self) -> u64 {
        u64::from(self.worlds) * u64::from(self.updates) * 24
    }

    fn label(self, name: &str) -> String {
        format!(
            "g1_live backend={name} seed={} worlds={} steps=24 updates={}",
            self.seed, self.worlds, self.updates
        )
    }

    fn parse(self, log: &str, name: &str) -> Result<Vec<f64>> {
        let mut labels = log.lines().filter(|s| s.starts_with("g1_live "));
        ensure!(
            labels.next() == Some(&*self.label(name)) && labels.next().is_none(),
            "invalid backend or seed"
        );
        let mut times = Vec::new();
        for line in log
            .lines()
            .filter(|s| s.starts_with("rumoca_mjlab_sample "))
        {
            let row = record(line)?;
            ensure!(
                row.get("mode") == Some(&"deterministic")
                    && number(&row, "worlds")? == u64::from(self.worlds)
                    && number(&row, "updates")? == u64::from(self.updates)
                    && number(&row, "warmup_updates")? == u64::from(self.updates)
                    && number(&row, "transitions")? == self.transitions()
                    && number(&row, "worlds_with_iteration_flags")? == 0
                    && number(&row, "falls")? <= self.transitions(),
                "invalid training sample"
            );
            let change = row
                .get("max_change")
                .context("missing network delta")?
                .parse::<f64>()?;
            let reward = row
                .get("mean_reward")
                .context("missing reward")?
                .parse::<f64>()?;
            ensure!(
                change.is_finite() && change > 0. && reward.is_finite(),
                "missing learning update"
            );
            training_samples::append(
                &mut times,
                number(&row, "sample")?,
                row.get("wall_seconds")
                    .context("missing update duration")?
                    .parse()?,
            )?;
        }
        ensure!(
            times.len() == self.samples as usize,
            "incomplete G1 sample set"
        );
        Ok(times)
    }
}

type Manifest = BTreeMap<PathBuf, (u64, String)>;

fn manifest(root: &Path, dir: &Path, files: &mut Manifest) -> Result<()> {
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let path = entry.path();
        if entry.file_type()?.is_dir() {
            manifest(root, &path, files)?;
        } else {
            let size = entry.metadata()?.len();
            ensure!(
                entry.file_type()?.is_file() && size > 0,
                "invalid record {}",
                path.display()
            );
            files.insert(path.strip_prefix(root)?.to_owned(), (size, hash(&path)?));
        }
    }
    Ok(())
}

fn capture_files(dir: &Path, trial: Trial) -> Result<Manifest> {
    let mut files = Manifest::new();
    manifest(dir, dir, &mut files)?;
    let bytes = trial.transitions() * 4;
    for (path, n) in [
        ("physics.bin", bytes * 109),
        ("deterministic/rewards.bin", bytes),
        ("deterministic/dones.bin", bytes),
        ("deterministic/noise.bin", bytes * 29),
    ] {
        ensure!(
            files.get(Path::new(path)).map(|v| v.0) == Some(n),
            "missing or incomplete {path}"
        );
    }
    let root = dir.join("deterministic");
    for update in 1..=trial.updates {
        let prefix = root.join(format!("update-{update:03}"));
        for file in [
            "observations",
            "actions",
            "returns",
            "advantages",
            "losses",
            "old_log_prob",
            "actor/first_w0",
            "critic/first_w0",
            "actor/updated_w0",
            "critic/updated_w0",
        ] {
            ensure!(
                prefix.join(format!("{file}.bin")).is_file(),
                "missing {file} in update {update}"
            );
        }
    }
    Ok(files)
}

fn check_equal(first: &Manifest, second: &Manifest) -> Result<()> {
    ensure!(
        !first.is_empty() && first.len() == second.len(),
        "different trajectory manifest lengths"
    );
    for (path, expected) in first {
        ensure!(
            second.get(path) == Some(expected),
            "G1 PPO replay diverged at {}",
            path.display()
        );
    }
    Ok(())
}

fn write_files(path: &Path, files: &Manifest) -> Result<()> {
    let mut text = String::from("file\tbytes\tsha256\n");
    for (file, (size, sha)) in files {
        writeln!(&mut text, "{}\t{size}\t{sha}", file.display())?;
    }
    fs::write(path, text)?;
    Ok(())
}

impl Study {
    fn arm(
        &self,
        root: &Path,
        trial: Trial,
        name: &str,
        capture: Option<&Path>,
        log: &Path,
    ) -> Result<String> {
        let engine = match name {
            "rumoca" => Engine::Rumoca(&self.rumoca),
            "nabla" => Engine::Nabla(&self.nabla),
            _ => anyhow::bail!("unknown physics engine"),
        };
        let mut run = command(root, &self.workload, engine, trial.seed, capture)?;
        let file = File::create_new(log)?;
        let status = run.stdout(file.try_clone()?).stderr(file).status()?;
        ensure!(status.success(), "G1 {name} failed. See {}", log.display());
        let text = fs::read_to_string(log)?;
        ensure!(
            text.lines()
                .filter(|s| s.starts_with("G1 PPO checked "))
                .count()
                == 3,
            "expected all three one-interval checks"
        );
        Ok(text)
    }

    fn verify(&self, root: &Path, dir: &Path, trial: Trial) -> Result<(String, String)> {
        let mut captures = Vec::new();
        for name in ["rumoca", "nabla"] {
            let tmp = tempfile::tempdir_in(dir)?;
            let target = tmp.path().join("capture");
            let log = self.arm(
                root,
                trial,
                name,
                Some(&target),
                &dir.join(format!("{name}-check.log")),
            )?;
            ensure!(
                log.contains(&trial.label(name))
                    && log.contains("Timing disabled.")
                    && !log.contains("rumoca_mjlab_sample "),
                "mixed verification and timing"
            );
            captures.push(capture_files(&target, trial)?);
        }
        check_equal(&captures[0], &captures[1])?;
        let manifest = dir.join("identical.tsv");
        write_files(&manifest, &captures[0])?;
        Ok((
            hash(&manifest)?,
            captures[0][Path::new("deterministic/noise.bin")].1.clone(),
        ))
    }

    fn pair(
        &self,
        root: &Path,
        trial: Trial,
        index: usize,
        samples: &mut File,
        seen: &mut BTreeSet<String>,
    ) -> Result<[f64; 2]> {
        let dir = self.output.join(trial.seed.to_string());
        fs::create_dir(&dir)?;
        let (digest, noise) = self.verify(root, &dir, trial)?;
        ensure!(
            seen.insert(noise),
            "reused the same noise across distinct seeds"
        );
        let mut logs = [0.0; 2];
        for (pass, position) in [(0, 0), (0, 1), (1, 0), (1, 1)] {
            let i = (pass + position + index) % 2;
            let name = ["nabla", "rumoca"][i];
            let text = self.arm(
                root,
                trial,
                name,
                None,
                &dir.join(format!("block-{pass}-{position}-{name}.log")),
            )?;
            let times = trial.parse(&text, name)?;
            for (round, seconds) in times.iter().enumerate() {
                writeln!(
                    samples,
                    "{}\t{}\t{pass}\t{position}\t{name}\t{}\t{}\t{}\t{seconds:.9}\t{digest}",
                    trial.worlds,
                    trial.seed,
                    round + 1,
                    trial.updates,
                    trial.transitions()
                )?;
            }
            logs[i] += (trial.transitions() as f64 / median(&times)).ln() * 0.5;
        }
        println!(
            "Seed {} passed all state and learner checks, Rumoca / Nabla {:.5}x",
            trial.seed,
            (logs[1] - logs[0]).exp()
        );
        Ok(logs)
    }

    fn inputs(&self) -> Result<Manifest> {
        let w = &self.workload;
        let mut files = Manifest::new();
        let mut add = |name: &str, path: &Path| -> Result<()> {
            files.insert(name.into(), (fs::metadata(path)?.len(), hash(path)?));
            Ok(())
        };
        add("nabla.so", &self.nabla)?;
        add("task.cubin", &w.task.join("task.cubin"))?;
        add("cublaslt", &w.cublaslt)?;
        add("reference.tsv", &w.reference.join("sha256.tsv"))?;
        for name in ["control.cubin", "control.consumer.cubin"] {
            add(name, &self.rumoca.join(name))?;
        }
        for name in [
            "mlp.cubin",
            "gradient/mlp_gradient.cubin",
            "schedule/mlp_schedule.cubin",
            "returns/mlp_returns.cubin",
            "mlp_sampling.cubin",
        ] {
            add(name, &w.policy.join(name))?;
        }
        for name in ["actor/000", "critic/000"] {
            manifest(&w.initial, &w.initial.join(name), &mut files)?;
        }
        Ok(files)
    }

    pub(super) fn run(&self, root: &Path) -> Result<()> {
        let n = self.seeds.len();
        ensure!(
            (if self.smoke { n == 1 } else { n >= 4 })
                && self.seeds.iter().collect::<BTreeSet<_>>().len() == n,
            "use one seed for --smoke, otherwise at least four distinct seeds"
        );
        let worlds = worlds(&self.workload.reference)?;
        ensure!(self.workload.samples >= 5, "at least five samples per arm");
        let original = self.inputs()?;
        fs::create_dir(&self.output)?;
        write_files(&self.output.join("inputs.tsv"), &original)?;
        let mut samples = File::create_new(self.output.join("samples.tsv"))?;
        writeln!(
            samples,
            "worlds\tseed\tblock\tposition\tengine\tsample\tupdates\ttransitions\twall_seconds\ttrajectory_sha256"
        )?;
        let mut reference = Vec::new();
        let mut native = Vec::new();
        let mut ratios = Vec::new();
        let mut seen = BTreeSet::new();
        for (index, &seed) in self.seeds.iter().enumerate() {
            let trial = Trial {
                worlds,
                seed,
                updates: self.workload.updates,
                samples: self.workload.samples,
            };
            let [baseline, rumoca] = self.pair(root, trial, index, &mut samples, &mut seen)?;
            reference.push(baseline);
            native.push(rumoca);
            ratios.push(rumoca - baseline);
        }
        ensure!(
            original == self.inputs()?,
            "deployment changed during study"
        );
        if self.smoke {
            return Ok(());
        }
        let [lo, hi] = interval(&ratios);
        let summary = format!(
            "worlds\tseeds\tnabla_steps_s\trumoca_steps_s\tratio\tlo95\thi95\n{worlds}\t{n}\t{:.6}\t{:.6}\t{:.8}\t{lo:.8}\t{hi:.8}\n",
            mean(&reference).exp(),
            mean(&native).exp(),
            mean(&ratios).exp()
        );
        fs::write(self.output.join("rates.tsv"), &summary)?;
        print!("{summary}");
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const TRIAL: Trial = Trial {
        worlds: 1,
        seed: 11,
        updates: 2,
        samples: 1,
    };
    const SAMPLE: &str = "g1_live backend=nabla seed=11 worlds=1 steps=24 updates=2\nrumoca_mjlab_sample mode=deterministic worlds=1 updates=2 sample=1 transitions=48 wall_seconds=0.01 warmup_updates=2 mean_reward=-0.4 falls=1 max_change=0.001 worlds_with_iteration_flags=0";

    #[test]
    fn time_the_entire_update_in_each_arm() {
        assert_eq!(TRIAL.parse(SAMPLE, "nabla").unwrap(), [0.01]);
        assert!(TRIAL.parse(SAMPLE, "rumoca").is_err());
        for (from, to) in [
            ("seed=11", "seed=17"),
            ("transitions=48", "transitions=24"),
            ("warmup_updates=2", "warmup_updates=1"),
            ("sample=1", "sample=2"),
            ("max_change=0.001", "max_change=0"),
            ("wall_seconds=0.01", "wall_seconds=NaN"),
            ("flags=0", "flags=1"),
            ("falls=1", "falls=49"),
        ] {
            assert!(
                TRIAL.parse(&SAMPLE.replace(from, to), "nabla").is_err(),
                "{to}"
            );
        }
        assert!(
            TRIAL
                .parse(&format!("{SAMPLE}\n{SAMPLE}"), "nabla")
                .is_err()
        );
    }

    #[test]
    fn reject_empty_and_different_state_replays() {
        let mut a = Manifest::new();
        assert!(check_equal(&a, &a).is_err());
        a.insert("physics.bin".into(), (436, "a".into()));
        assert!(check_equal(&a, &a).is_ok());
        let mut b = a.clone();
        b.insert("physics.bin".into(), (436, "b".into()));
        assert!(check_equal(&a, &b).is_err());
    }
}
