// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the generated full-batch PPO update to the actor's live weights.

mod gradient_profile;
mod ppo_check;

use rumoca_exec_cuda::{
    CUdeviceptr, CUmodule, CUstream, CudaDriver, CudaGraph, CudaGraphStage,
    CudaKernelArgument as Arg, CudaKernelStage,
};
use rumoca_phase_schedule::worksharing::grid::Partition;
use std::{
    cell::Cell,
    error::Error,
    fs,
    path::{Path, PathBuf},
    sync::OnceLock,
};
type Result<T> = std::result::Result<T, Box<dyn Error>>;

pub(crate) const DECISIONS: usize = 6;
static HORIZON: OnceLock<usize> = OnceLock::new();

/// Freeze the number of decisions before sizing the first graph or allocation.
#[allow(dead_code, reason = "MicroDuck uses the default six-decision episode")]
pub(crate) fn set_decisions(n: usize) -> Result<()> {
    if !matches!(n, DECISIONS | 24) {
        return Err(format!("expected 6 or 24 decisions per PPO update, got {n}").into());
    }
    let current = *HORIZON.get_or_init(|| n);
    if current != n {
        return Err(
            format!("PPO horizon already fixed at {current} decisions, requested {n}").into(),
        );
    }
    Ok(())
}

pub(crate) fn decisions() -> usize {
    *HORIZON.get_or_init(|| DECISIONS)
}

pub(crate) fn transitions() -> usize {
    crate::worlds() as usize * decisions()
}

fn check_horizon(expected: usize, marker: Option<u32>) -> Result<()> {
    // Only the original six-decision policy modules predate the marker.
    let compiled = marker.map_or(DECISIONS, |value| value as usize);
    if compiled != expected {
        return Err(format!(
            "policy_update.cubin was built for {compiled} decisions, expected {expected}"
        )
        .into());
    }
    Ok(())
}

struct Source<'d> {
    root: PathBuf,
    device: &'d CudaDriver,
}

pub(crate) fn episode_path(root: &Path, index: usize) -> PathBuf {
    if index == 0 {
        root.to_owned()
    } else {
        root.join(format!("update_{index}"))
    }
}

impl Source<'_> {
    fn words<const WIDTH: usize>(&self, name: &str, cells: usize) -> Result<Vec<[u8; WIDTH]>> {
        let bytes = fs::read(self.root.join(format!("{name}.bin")))?;
        let (words, rest) = bytes.as_chunks();
        if !rest.is_empty() || words.len() != cells {
            return Err(format!("wrong word count for {name}").into());
        }
        Ok(words.to_vec())
    }

    fn read(&self, address: CUdeviceptr, n: usize) -> Result<Vec<f64>> {
        let mut values = vec![0.; n];
        self.device.copy_d2h(&mut values, address)?;
        Ok(values)
    }

    fn check_output(&self, name: &str, address: CUdeviceptr) -> Result<Vec<f64>> {
        let actual = self.read(address, PARAMETERS)?;
        let expected = self.words::<8>(name, PARAMETERS)?;
        for (i, (&value, word)) in actual.iter().zip(expected).enumerate() {
            if !value.is_finite() || value.to_le_bytes() != word {
                return Err(format!(
                    "{}: {name}[{i}] got {value:?}, expected {:?}",
                    self.root.display(),
                    f64::from_le_bytes(word)
                )
                .into());
            }
        }
        Ok(actual)
    }

    fn normalized_noise(&self) -> Result<CUdeviceptr> {
        let mut noise = self.words::<8>("policy_noise", transitions() * ACTIONS)?;
        for value in &mut noise {
            *value = (f64::from_le_bytes(*value) / SIGMA).to_le_bytes();
        }
        self.upload(&noise, 0)
    }

    fn upload<const WIDTH: usize>(
        &self,
        cells: &[[u8; WIDTH]],
        tail: usize,
    ) -> Result<CUdeviceptr> {
        let mut bytes = Vec::with_capacity((cells.len() + tail) * WIDTH);
        bytes.extend_from_slice(cells.as_flattened());
        bytes.resize((cells.len() + tail) * WIDTH, 0);
        let address = self.device.alloc_bytes(bytes.len())?;
        self.device.copy_bytes_h2d(address, &bytes)?;
        Ok(address)
    }
}

pub(crate) fn copy(
    source: CUdeviceptr,
    destination: CUdeviceptr,
    bytes: usize,
) -> CudaGraphStage<'static> {
    CudaGraphStage::Copy {
        source,
        destination,
        bytes,
        predecessors: &[],
    }
}

pub(crate) fn clear(destination: CUdeviceptr, bytes: usize) -> CudaGraphStage<'static> {
    CudaGraphStage::Fill {
        destination,
        byte: 0,
        bytes,
        predecessors: &[],
    }
}

pub(crate) fn enqueue<const N: usize>(graphs: [&CudaGraph<'_>; N]) -> Result<()> {
    for graph in graphs {
        unsafe { graph.enqueue(CUstream::null()) }?;
    }
    Ok(())
}

const FEATURES: usize = 32;
const ACTIONS: usize = 29;
const PARAMETERS: usize = (ACTIONS + 1) * FEATURES;
const BYTES: usize = size_of::<f64>() * PARAMETERS;
const SIGMA: f64 = 0.05;

struct Buffers {
    observations: CUdeviceptr,
    rewards: CUdeviceptr,
    initial: CUdeviceptr,
    old: CUdeviceptr,
    weights: CUdeviceptr,
    first: CUdeviceptr,
    second: CUdeviceptr,
    prediction: CUdeviceptr,
    advantage: CUdeviceptr,
    slopes: CUdeviceptr,
    gradient: CUdeviceptr,
    divisor: CUdeviceptr,
}

impl Buffers {
    fn new(
        source: &Source<'_>,
        weights: CUdeviceptr,
        (observations, rewards): (CUdeviceptr, CUdeviceptr),
    ) -> Result<Self> {
        let alloc = |n| source.device.alloc::<f64>(n);
        let initial = source.words::<8>("policy_weights", ACTIONS * FEATURES)?;
        let transitions = transitions();
        Ok(Self {
            observations,
            rewards,
            weights,
            initial: source.upload(&initial, FEATURES)?,
            old: alloc(PARAMETERS)?,
            first: alloc(PARAMETERS)?,
            second: alloc(PARAMETERS)?,
            prediction: alloc(transitions * (ACTIONS + 2))?,
            advantage: alloc(transitions * 2)?,
            slopes: alloc(transitions * (ACTIONS + 1))?,
            gradient: alloc(PARAMETERS)?,
            divisor: alloc(1)?,
        })
    }

    fn epoch(&self, step: u32, noise: CUdeviceptr) -> [(&'static str, usize, Vec<Arg>); 6] {
        use Arg::{Address as Ptr, Unsigned};
        let worlds = crate::worlds();
        let transitions = transitions();
        [
            (
                "predict_worlds",
                transitions * (ACTIONS + 1),
                vec![
                    Ptr(self.weights),
                    Ptr(self.old),
                    Ptr(self.observations),
                    Ptr(self.prediction),
                    Unsigned(worlds),
                ],
            ),
            (
                "advantage",
                worlds as usize,
                vec![
                    Ptr(self.prediction),
                    Ptr(self.rewards),
                    Ptr(self.advantage),
                    Unsigned(worlds),
                ],
            ),
            (
                "slopes",
                transitions,
                vec![
                    Ptr(self.prediction),
                    Ptr(self.advantage),
                    Ptr(noise),
                    Ptr(self.slopes),
                    Unsigned(worlds),
                ],
            ),
            (
                "gradient",
                PARAMETERS,
                vec![
                    Ptr(self.slopes),
                    Ptr(self.observations),
                    Ptr(self.gradient),
                    Unsigned(worlds),
                ],
            ),
            (
                "divisor",
                1,
                vec![Ptr(self.gradient), Ptr(self.divisor), Unsigned(worlds)],
            ),
            (
                "adam",
                PARAMETERS,
                vec![
                    Ptr(self.weights),
                    Ptr(self.first),
                    Ptr(self.second),
                    Ptr(self.gradient),
                    Ptr(self.divisor),
                    Unsigned(step),
                ],
            ),
        ]
    }

    fn update<'d>(
        &self,
        source: &Source<'d>,
        module: CUmodule,
        noise: CUdeviceptr,
        steps: std::ops::RangeInclusive<u32>,
        gradient: Partition,
    ) -> Result<CudaGraph<'d>> {
        // WarpUpdate captures all epochs on one stream. Each predict after
        // epoch one reads the weights written by the preceding Adam node.
        let mut nodes = Vec::new();
        if *steps.start() > 1 {
            // Freeze this rollout's actor and critic before the first Adam mutation.
            nodes.push(copy(self.weights, self.old, BYTES));
        }
        let stages: Vec<_> = steps.flat_map(|step| self.epoch(step, noise)).collect();
        let parents: Vec<_> = (0..stages.len()).collect();
        for (name, cells, arguments) in &stages {
            let i = nodes.len();
            let (blocks, threads) = match (*name, *cells) {
                ("gradient", PARAMETERS) => (gradient.blocks(), gradient.threads()),
                ("gradient", _) => return Err("wrong policy gradient extent".into()),
                (_, 1) => (1, 1),
                _ => (u32::try_from(*cells)?.div_ceil(128), 128),
            };
            nodes.push(CudaGraphStage::Kernel(CudaKernelStage {
                function: source
                    .device
                    .get_function(module, &format!("hosted_policy_{name}"))?,
                grid: [blocks, 1, 1],
                block: [threads, 1, 1],
                shared_bytes: 0,
                arguments,
                predecessors: &parents[i.saturating_sub(1)..i],
            }));
        }
        // Each stage reads results from its immediate predecessor. All storage is
        // device-owned for the lifetime of the controller and the replay graphs.
        Ok(unsafe { source.device.build_graph(&nodes) }?)
    }
}

struct Episode<'d> {
    source: Source<'d>,
    graph: CudaGraph<'d>,
    noise: CUdeviceptr,
    first_step: usize,
}

// Retain the exact GPU result only during untimed, episode-by-episode verification.
// Reusing the CPU approximation as the next starting state would compound libm differences.
struct Verified {
    index: usize,
    weights: Vec<f64>,
    first: Vec<f64>,
    second: Vec<f64>,
}

impl Verified {
    fn state(&self) -> ppo_check::Update<'_> {
        ppo_check::Update {
            weights: &self.weights,
            first: &self.first,
            second: &self.second,
        }
    }
}

pub(crate) struct Learner<'d> {
    buffers: Buffers,
    reset: CudaGraph<'d>,
    schedule: Vec<Episode<'d>>,
    gradient: Partition,
    epochs: usize,
    verified: Cell<Option<Verified>>,
}

fn adam_steps(index: usize, epochs: usize) -> Result<std::ops::RangeInclusive<u32>> {
    if epochs == 0 {
        return Err("expected at least one PPO epoch".into());
    }
    let completed = index.checked_mul(epochs).ok_or("PPO step overflow")?;
    let final_step = completed.checked_add(epochs).ok_or("PPO step overflow")?;
    // The scalar checker uses powi for Adam bias correction.
    i32::try_from(final_step)?;
    Ok((completed as u32 + 1)..=final_step as u32)
}

impl<'d> Learner<'d> {
    pub(crate) fn new_schedule(
        device: &'d CudaDriver,
        root: &Path,
        weights: CUdeviceptr,
        inputs: (CUdeviceptr, CUdeviceptr),
        updates: usize,
    ) -> Result<Self> {
        let source = Source {
            device,
            root: root.to_owned(),
        };
        let epochs = usize::try_from(i64::from_le_bytes(source.words("ppo_epochs", 1)?[0]))?;
        let last = updates
            .checked_sub(1)
            .ok_or("expected at least one PPO update")?;
        adam_steps(last, epochs)?;
        let module = device.load_cubin(&root.join("policy_update.cubin"))?;
        check_horizon(
            decisions(),
            device.optional_global_u32(module, "HostedPolicyDecisionsV1")?,
        )?;
        gradient_profile::if_requested(device, module)?;
        let gradient = gradient_profile::partition(device, module)?;
        let buffers = Buffers::new(&source, weights, inputs)?;
        let reset = unsafe {
            device.build_graph(&[
                copy(buffers.initial, weights, BYTES),
                copy(buffers.initial, buffers.old, BYTES),
                clear(buffers.first, BYTES),
                clear(buffers.second, BYTES),
            ])
        }?;
        let mut schedule = Vec::with_capacity(updates);
        for index in 0..updates {
            let source = Source {
                device,
                root: episode_path(root, index),
            };
            let noise = source.normalized_noise()?;
            let steps = adam_steps(index, epochs)?;
            let first_step = *steps.start() as usize;
            let graph = buffers.update(&source, module, noise, steps, gradient)?;
            schedule.push(Episode {
                source,
                graph,
                noise,
                first_step,
            });
        }
        let learner = Self {
            buffers,
            reset,
            schedule,
            gradient,
            epochs,
            verified: Cell::new(None),
        };
        println!(
            "Hosted PPO gradient block {} threads",
            learner.gradient_threads()
        );
        Ok(learner)
    }

    pub(crate) fn gradient_threads(&self) -> u32 {
        self.gradient.threads()
    }

    fn episode(&self, index: usize) -> Result<&Episode<'d>> {
        self.schedule
            .get(index)
            .ok_or_else(|| format!("PPO update {index} is outside the schedule").into())
    }

    pub(crate) fn reset(&self) -> Result<()> {
        self.verified.set(None);
        enqueue([&self.reset])
    }

    pub(crate) fn train_at(&self, index: usize) -> Result<()> {
        enqueue([&self.episode(index)?.graph])
    }

    /// Check one complete PPO update after synchronization. The deterministic
    /// reference measures drift because the atomic rollout can change the inputs.
    #[allow(
        dead_code,
        reason = "Only live rollout comparisons use the nondeterministic learner check"
    )]
    pub(crate) fn check_atomic_update(&self, report: bool, record: Option<&Path>) -> Result<()> {
        let [episode] = self.schedule.as_slice() else {
            return Err("atomic comparison requires one PPO update".into());
        };
        let source = &episode.source;
        let b = &self.buffers;
        let read = |name: &str, ptr, count| -> Result<Vec<f64>> {
            let values = source.read(ptr, count)?;
            if let Some(i) = values.iter().position(|v| !v.is_finite()) {
                return Err(format!("nonfinite atomic PPO {name}[{i}]").into());
            }
            Ok(values)
        };
        let samples = transitions();
        let noise = read("noise", episode.noise, samples * ACTIONS)?;
        let draws = source.words::<8>("policy_noise", noise.len())?;
        if !noise
            .iter()
            .zip(draws)
            .all(|(&v, raw)| v == f64::from_le_bytes(raw) / SIGMA)
        {
            return Err("atomic PPO used different standardized noise".into());
        }
        read("prediction", b.prediction, samples * (ACTIONS + 2))?;
        read("advantage", b.advantage, samples * 2)?;
        read("slopes", b.slopes, samples * (ACTIONS + 1))?;
        read("gradient", b.gradient, PARAMETERS)?;
        if read("divisor", b.divisor, 1)?[0] < samples as f64 {
            return Err("invalid atomic PPO gradient divisor".into());
        }
        let behavior = read("behavior", b.old, PARAMETERS)?;
        if behavior != read("initial", b.initial, PARAMETERS)? {
            return Err("atomic PPO changed the frozen behavior weights".into());
        }
        let weights = read("weights", b.weights, PARAMETERS)?;
        let first = read("first", b.first, PARAMETERS)?;
        let second = read("second", b.second, PARAMETERS)?;
        let critic = ACTIONS * FEATURES;
        if weights[..critic] == behavior[..critic] || weights[critic..] == behavior[critic..] {
            return Err("atomic PPO must change both actor and critic".into());
        }
        if second.iter().any(|&v| v < 0.) {
            return Err("negative atomic PPO second moment".into());
        }
        if let Some(dir) = record {
            for (name, values) in [
                ("ppo_weights", &weights),
                ("ppo_first", &first),
                ("ppo_second", &second),
            ] {
                let bytes: Vec<_> = values.iter().flat_map(|v| v.to_le_bytes()).collect();
                fs::write(dir.join(format!("{name}.bin")), bytes)?;
            }
        }
        if !report {
            return Ok(());
        }
        // Recompute PPO from this warmup's captured transitions before comparing
        // its result to the separately simulated deterministic rollout.
        ppo_check::verify(
            ppo_check::Rollout {
                observations: &source.read(b.observations, samples * FEATURES)?,
                rewards: &source.read(b.rewards, samples)?,
                noise: &noise,
                behavior: &behavior,
            },
            None,
            ppo_check::Update {
                weights: &weights,
                first: &first,
                second: &second,
            },
            episode.first_step,
            self.epochs,
        )?;
        let mut different = 0;
        let mut worst = 0.0_f64;
        for (name, actual) in [
            ("ppo_weights", weights),
            ("ppo_first", first),
            ("ppo_second", second),
        ] {
            let expected = source.words::<8>(name, PARAMETERS)?;
            if expected.iter().any(|&v| !f64::from_le_bytes(v).is_finite()) {
                return Err(format!("nonfinite deterministic {name}").into());
            }
            for (got, reference) in actual
                .into_iter()
                .zip(expected.into_iter().map(f64::from_le_bytes))
            {
                different += usize::from(got != reference);
                worst = worst.max((got - reference).abs());
            }
        }
        println!(
            "Atomic PPO warmup, {} epochs, {different}/{} actor, critic and Adam values differ from deterministic, max abs {worst:e}",
            self.epochs,
            3 * PARAMETERS
        );
        Ok(())
    }

    pub(crate) fn check_at(&self, index: usize, verify: bool) -> Result<()> {
        let episode = self.episode(index)?;
        let source = &episode.source;
        let b = &self.buffers;
        let result = Verified {
            index,
            weights: source.check_output("ppo_weights", b.weights)?,
            first: source.check_output("ppo_first", b.first)?,
            second: source.check_output("ppo_second", b.second)?,
        };
        if !verify {
            return Ok(());
        }
        let previous = self.verified.take();
        if previous.as_ref().map_or(0, |p| p.index + 1) != index {
            return Err(format!(
                "PPO verification must cover each preceding update before {index}"
            )
            .into());
        }
        let behavior = source.read(b.old, PARAMETERS)?;
        let critic = ACTIONS * FEATURES;
        if behavior[..critic] == result.weights[..critic]
            || behavior[critic..] == result.weights[critic..]
        {
            return Err("PPO must change both actor and critic".into());
        }
        let transitions = transitions();
        let input = ppo_check::Rollout {
            observations: &source.read(b.observations, transitions * FEATURES)?,
            rewards: &source.read(b.rewards, transitions)?,
            noise: &source.read(episode.noise, transitions * ACTIONS)?,
            behavior: &behavior,
        };
        ppo_check::verify(
            input,
            previous.as_ref().map(Verified::state),
            result.state(),
            episode.first_step,
            self.epochs,
        )?;
        self.verified.set(Some(result));
        println!(
            "Hosted PPO: {} epochs, {} bitwise actor, critic and Adam words",
            self.epochs,
            3 * PARAMETERS
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn update_module_must_match_the_rollout_horizon() -> Result<()> {
        for invalid in [0, 1, 12, 25] {
            assert!(set_decisions(invalid).is_err());
        }
        check_horizon(6, None)?;
        check_horizon(6, Some(6))?;
        check_horizon(24, Some(24))?;
        assert!(check_horizon(6, Some(24)).is_err());
        assert!(check_horizon(24, None).is_err());
        assert!(check_horizon(24, Some(6)).is_err());
        assert!(check_horizon(24, Some(0)).is_err());
        Ok(())
    }

    #[test]
    fn episode_batch_is_independent_of_the_adam_step_and_horizon() {
        let buffers = Buffers {
            observations: 1,
            rewards: 2,
            initial: 3,
            old: 4,
            weights: 5,
            first: 6,
            second: 7,
            prediction: 8,
            advantage: 9,
            slopes: 10,
            gradient: 11,
            divisor: 12,
        };
        let worlds = crate::worlds();
        let step = worlds + 1;
        let episodes = worlds as usize;
        let expected = [
            ("predict_worlds", episodes * 6 * 30, 5, worlds),
            ("advantage", episodes, 4, worlds),
            ("slopes", episodes * 6, 5, worlds),
            ("gradient", 960, 4, worlds),
            ("divisor", 1, 3, worlds),
            ("adam", 960, 6, step),
        ];
        for ((name, cells, args), (entry, size, arity, scalar)) in
            buffers.epoch(step, 13).into_iter().zip(expected)
        {
            assert_eq!((name, cells, args.len()), (entry, size, arity));
            assert!(matches!(args.last(), Some(Arg::Unsigned(value)) if *value == scalar));
        }
    }

    #[test]
    fn schedule_keeps_original_paths_and_continues_adam_steps() -> Result<()> {
        let root = Path::new("trace");
        assert_eq!(episode_path(root, 0), root);
        assert_eq!(episode_path(root, 2), root.join("update_2"));
        assert_eq!(adam_steps(0, 5)?, 1..=5);
        assert_eq!(adam_steps(1, 5)?, 6..=10);
        assert_eq!(adam_steps(2, 5)?, 11..=15);
        assert!(adam_steps(0, 0).is_err());
        assert!(adam_steps(usize::MAX, 2).is_err());
        assert!(adam_steps(i32::MAX as usize, 1).is_err());
        Ok(())
    }
}
