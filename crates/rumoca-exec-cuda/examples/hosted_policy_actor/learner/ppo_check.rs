// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Independent scalar check of the generated HostedPPO update after timing.
//! Recompute from the recorded behavior rollout, never the device's target or gradient.

use super::{Result, transitions};

const FEATURES: usize = 32;
const ACTIONS: usize = 29;
const CRITIC: usize = ACTIONS * FEATURES;
const PARAMETERS: usize = CRITIC + FEATURES;
const SIGMA: f64 = 0.05;
const CLIP: f64 = 0.2;

pub(super) struct Rollout<'a> {
    pub(super) observations: &'a [f64],
    pub(super) rewards: &'a [f64],
    pub(super) noise: &'a [f64],
    pub(super) behavior: &'a [f64],
}

#[derive(Clone, Copy)]
pub(super) struct Update<'a> {
    pub(super) weights: &'a [f64],
    pub(super) first: &'a [f64],
    pub(super) second: &'a [f64],
}

#[derive(Clone, Copy, Default)]
struct Target {
    advantage: f64,
    value: f64,
    old_value: f64,
}

struct Optimizer {
    weights: [f64; PARAMETERS],
    first: [f64; PARAMETERS],
    second: [f64; PARAMETERS],
}

fn dot(a: &[f64], b: &[f64]) -> f64 {
    a.iter().zip(b).fold(0.0, |sum, (x, y)| sum + x * y)
}

impl Rollout<'_> {
    fn check(&self) -> Result<()> {
        let samples = transitions();
        for (name, values, count) in [
            ("observations", self.observations, samples * FEATURES),
            ("rewards", self.rewards, samples),
            ("noise", self.noise, samples * ACTIONS),
            ("behavior", self.behavior, PARAMETERS),
        ] {
            if values.len() != count || values.iter().any(|x| !x.is_finite()) {
                return Err(format!("PPO {name} must contain {count} finite values").into());
            }
        }
        Ok(())
    }

    fn observation(&self, sample: usize) -> &[f64] {
        &self.observations[sample * FEATURES..][..FEATURES]
    }

    // PPO.advantages with the last transition terminal. Behavior values remain
    // fixed across all optimization epochs even as the current critic changes.
    fn targets(&self) -> Vec<Target> {
        let worlds = crate::worlds() as usize;
        let samples = self.rewards.len();
        let mut targets = vec![Target::default(); samples];
        for world in 0..worlds {
            let (mut next_value, mut next_advantage) = (0.0, 0.0);
            for sample in (world..samples).step_by(worlds).rev() {
                let old_value = dot(&self.behavior[CRITIC..], self.observation(sample));
                let residual = self.rewards[sample] + 0.99 * next_value - old_value;
                let advantage = residual + 0.99 * 0.95 * next_advantage;
                targets[sample] = Target {
                    advantage,
                    value: advantage + old_value,
                    old_value,
                };
                next_advantage = advantage;
                next_value = old_value;
            }
        }
        targets
    }

    fn slopes(&self, sample: usize, weights: &[f64], target: Target) -> [f64; ACTIONS + 1] {
        let observation = self.observation(sample);
        let noise = &self.noise[sample * ACTIONS..][..ACTIONS];
        let mut shift = [0.0; ACTIONS];
        for (row, delta) in shift.iter_mut().enumerate() {
            let start = row * FEATURES;
            for (column, feature) in observation.iter().enumerate() {
                let index = start + column;
                *delta += (weights[index] - self.behavior[index]) * feature;
            }
            *delta /= SIGMA;
        }
        let ratio = (dot(&shift, noise) - 0.5 * dot(&shift, &shift)).exp();
        let clipped = (target.advantage >= 0.0 && ratio > 1.0 + CLIP)
            || (target.advantage < 0.0 && ratio < 1.0 - CLIP);
        let mut slopes = [0.0; ACTIONS + 1];
        if !clipped {
            let slope = -target.advantage * ratio / SIGMA;
            for row in 0..ACTIONS {
                slopes[row] = slope * (noise[row] - shift[row]);
            }
        }
        let value = dot(&weights[CRITIC..], observation);
        let clipped_value = target.old_value + (value - target.old_value).clamp(-CLIP, CLIP);
        let error = value - target.value;
        if error.powi(2) >= (clipped_value - target.value).powi(2) {
            slopes[ACTIONS] = 2.0 * error;
        }
        slopes
    }

    fn gradient(&self, weights: &[f64], targets: &[Target]) -> [f64; PARAMETERS] {
        let mut gradient = [0.0; PARAMETERS];
        // Inputs are decision-major. HostedPPO accumulates one world at a time.
        let worlds = crate::worlds() as usize;
        let samples = transitions();
        let order = (0..worlds).flat_map(|world| (world..samples).step_by(worlds));
        for sample in order {
            let slopes = self.slopes(sample, weights, targets[sample]);
            let observation = self.observation(sample);
            for (index, cell) in gradient.iter_mut().enumerate() {
                *cell += slopes[index / FEATURES] * observation[index % FEATURES];
            }
        }
        gradient
    }
}

impl Optimizer {
    fn advance(&mut self, gradient: &[f64; PARAMETERS], step: i32) -> Result<()> {
        const BETA1: f64 = 0.9;
        const BETA2: f64 = 0.999;
        let norm = dot(gradient, gradient).sqrt();
        if !norm.is_finite() {
            return Err(format!("non-finite PPO gradient norm at step {step}").into());
        }
        let divisor = norm.max(transitions() as f64);
        let correction1 = 1.0 - BETA1.powi(step);
        let correction2 = 1.0 - BETA2.powi(step);
        for (i, g) in gradient.iter().enumerate() {
            let direction = g / divisor;
            self.first[i] = BETA1 * self.first[i] + (1.0 - BETA1) * direction;
            self.second[i] = BETA2 * self.second[i] + (1.0 - BETA2) * direction.powi(2);
            self.weights[i] -= 0.001 * (self.first[i] / correction1)
                / ((self.second[i] / correction2).sqrt() + 1e-8);
        }
        Ok(())
    }

    fn resume(behavior: &[f64], previous: Option<Update<'_>>, step: usize) -> Result<Self> {
        let Some(previous) = previous else {
            if step != 1 {
                return Err("missing previous GPU state for continued PPO".into());
            }
            return Ok(Self {
                weights: behavior.try_into()?,
                first: [0.0; PARAMETERS],
                second: [0.0; PARAMETERS],
            });
        };
        if step == 1 {
            return Err("initial PPO update cannot inherit an optimizer state".into());
        }
        if !previous
            .weights
            .iter()
            .map(|v| v.to_bits())
            .eq(behavior.iter().map(|v| v.to_bits()))
        {
            return Err("PPO behavior differs from the previous GPU actor or critic".into());
        }
        Ok(Self {
            weights: previous.weights.try_into()?,
            first: previous.first.try_into()?,
            second: previous.second.try_into()?,
        })
    }

    fn recompute(
        rollout: Rollout<'_>,
        previous: Option<Update<'_>>,
        step: usize,
        epochs: usize,
    ) -> Result<Self> {
        if step == 0 || epochs == 0 {
            return Err("PPO needs a one-based Adam step and at least one epoch".into());
        }
        let last = step.checked_add(epochs - 1).ok_or("PPO step overflow")?;
        rollout.check()?;
        let mut state = Self::resume(rollout.behavior, previous, step)?;
        let targets = rollout.targets();
        for update in i32::try_from(step)?..=i32::try_from(last)? {
            state.advance(&rollout.gradient(&state.weights, &targets), update)?;
        }
        Ok(state)
    }
}

// Host libm and CUDA libdevice can round exp differently. Scale the
// tolerance separately for each head and moment so a large actor coefficient
// cannot mask a missing critic update or a much smaller second moment.
fn compare(name: &str, actual: &[f64], expected: &[f64; PARAMETERS]) -> Result<(usize, f64)> {
    if actual.len() != PARAMETERS {
        return Err(format!(
            "PPO {name} has {} values, expected {PARAMETERS}",
            actual.len()
        )
        .into());
    }
    let mut exact = 0;
    let mut worst = 0.0f64;
    for range in [0..CRITIC, CRITIC..PARAMETERS] {
        let scale = expected[range.clone()]
            .iter()
            .fold(0.0f64, |m, x| m.max(x.abs()));
        let tolerance = 256.0 * f64::EPSILON * scale;
        for i in range {
            let (got, want) = (actual[i], expected[i]);
            let error = (got - want).abs();
            if !got.is_finite() || !want.is_finite() || error > tolerance {
                return Err(format!(
                    "PPO {name}[{}, {}] got {got:?}, expected {want:?}, tolerance {tolerance:e}",
                    i / FEATURES,
                    i % FEATURES
                )
                .into());
            }
            exact += usize::from(got.to_bits() == want.to_bits());
            worst = worst.max(error);
        }
    }
    Ok((exact, worst))
}

pub(super) fn verify(
    rollout: Rollout<'_>,
    previous: Option<Update<'_>>,
    update: Update<'_>,
    step: usize,
    epochs: usize,
) -> Result<()> {
    let expected = Optimizer::recompute(rollout, previous, step, epochs)?;
    let (weights, dw) = compare("weights", update.weights, &expected.weights)?;
    let (first, dm) = compare("first moment", update.first, &expected.first)?;
    let (second, dv) = compare("second moment", update.second, &expected.second)?;
    println!(
        "HostedPPO CPU check over {epochs} epochs: {}/{} bitwise values, max abs errors weights {dw:e}, first {dm:e}, second {dv:e}",
        weights + first + second,
        PARAMETERS * 3
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn final_reward_reaches_all_24_decisions_of_its_world() {
        let worlds = crate::worlds() as usize;
        let samples = 24 * worlds;
        let observations = vec![0.0; samples * FEATURES];
        let mut rewards = vec![0.0; samples];
        rewards[samples - 1] = 1.0;
        let rollout = Rollout {
            observations: &observations,
            rewards: &rewards,
            noise: &[],
            behavior: &[0.0; PARAMETERS],
        };
        let targets = rollout.targets();
        let mut expected = 1.0;
        for step in targets.chunks_exact(worlds).rev() {
            assert_eq!(step[worlds - 1].advantage, expected);
            assert!(step[..worlds - 1].iter().all(|t| t.advantage == 0.0));
            expected *= 0.99 * 0.95;
        }
    }

    #[test]
    fn analytic_actor_and_critic_step_rejects_corrupt_device_results() {
        // An isolated terminal sample contributes to just two coefficients.
        // Earlier decisions have nonzero advantages but zero observations.
        let samples = transitions();
        let mut observations = vec![0.0; samples * FEATURES];
        let mut rewards = vec![0.0; samples];
        let mut noise = vec![0.0; samples * ACTIONS];
        let sample = samples - 1;
        observations[sample * FEATURES + 7] = 1.0;
        rewards[sample] = 1.0;
        noise[sample * ACTIONS + 2] = 0.5;
        let rollout = || Rollout {
            observations: &observations,
            rewards: &rewards,
            noise: &noise,
            behavior: &[0.0; PARAMETERS],
        };
        let actor = 2 * FEATURES + 7;
        let critic = CRITIC + 7;
        let mut weights = [0.0; PARAMETERS];
        let mut first = [0.0; PARAMETERS];
        let mut second = [0.0; PARAMETERS];
        let divisor = (samples as f64).max(104.0_f64.sqrt());
        for (index, gradient) in [(actor, -10.0), (critic, -2.0)] {
            let direction = gradient / divisor;
            first[index] = 0.1 * direction;
            second[index] = 0.001 * direction.powi(2);
            weights[index] = -0.001 * direction / (direction.abs() + 1e-8);
        }
        let valid = Update {
            weights: &weights,
            first: &first,
            second: &second,
        };
        assert!(verify(rollout(), None, valid, 1, 1).is_ok());
        let check = |weights: &[f64], first: &[f64], second: &[f64]| {
            verify(
                rollout(),
                None,
                Update {
                    weights,
                    first,
                    second,
                },
                1,
                1,
            )
        };
        let mut broken = weights;
        broken[critic] = 0.0;
        assert!(check(&broken, &first, &second).is_err());
        broken = first;
        broken[actor] *= -1.0;
        assert!(check(&weights, &broken, &second).is_err());
        broken = second;
        broken[critic] = 0.0;
        assert!(check(&weights, &first, &broken).is_err());
        broken = second;
        broken[actor] = f64::NAN;
        assert!(check(&weights, &first, &broken).is_err());
        assert!(verify(rollout(), None, valid, 0, 1).is_err());
        assert!(verify(rollout(), None, valid, 1, 0).is_err());
    }

    #[test]
    fn continued_ppo_uses_exact_behavior_and_cumulative_moment_corrections() -> Result<()> {
        // Zero observations isolate the two decaying moments and bias corrections.
        let mut behavior = [0.0; PARAMETERS];
        let mut first = [0.0; PARAMETERS];
        let mut second = [0.0; PARAMETERS];
        behavior[CRITIC] = -0.5;
        first[CRITIC] = 0.125;
        second[CRITIC] = 0.25;
        let previous = Update {
            weights: &behavior,
            first: &first,
            second: &second,
        };
        let samples = transitions();
        let observations = vec![0.0; samples * FEATURES];
        let rewards = vec![0.0; samples];
        let noise = vec![0.0; samples * ACTIONS];
        let rollout = || Rollout {
            observations: &observations,
            rewards: &rewards,
            noise: &noise,
            behavior: &behavior,
        };
        let mut weights = behavior;
        let mut m = first;
        let mut v = second;
        for step in 6..=10 {
            m[CRITIC] *= 0.9;
            v[CRITIC] *= 0.999;
            let corrected_m = m[CRITIC] / (1.0 - 0.9_f64.powi(step));
            let corrected_v = v[CRITIC] / (1.0 - 0.999_f64.powi(step));
            weights[CRITIC] -= 0.001 * corrected_m / (corrected_v.sqrt() + 1e-8);
        }
        let next = Update {
            weights: &weights,
            first: &m,
            second: &v,
        };
        verify(rollout(), Some(previous), next, 6, 5)?;
        assert!(verify(rollout(), None, next, 6, 5).is_err());
        assert!(verify(rollout(), Some(previous), next, 1, 5).is_err());
        assert!(verify(rollout(), Some(previous), next, 5, 5).is_err());
        let mut stale = behavior;
        stale[0] = -0.0;
        let stale_rollout = Rollout {
            behavior: &stale,
            ..rollout()
        };
        assert!(verify(stale_rollout, Some(previous), next, 6, 5).is_err());
        Ok(())
    }

    #[test]
    fn norm_clip_and_bias_correction_cover_two_epochs() {
        let mut state = Optimizer {
            weights: [0.0; PARAMETERS],
            first: [0.0; PARAMETERS],
            second: [0.0; PARAMETERS],
        };
        let mut gradient = [0.0; PARAMETERS];
        let samples = transitions();
        gradient[0] = 3.0 * samples as f64;
        gradient[CRITIC] = 4.0 * samples as f64;
        for step in 1..=2 {
            assert!(state.advance(&gradient, step).is_ok());
        }
        for (index, direction) in [(0, 0.6), (CRITIC, 0.8)] {
            let weight = -0.002 * direction / (direction + 1e-8);
            assert!((state.weights[index] - weight).abs() < 1e-15);
            assert!((state.first[index] - 0.19 * direction).abs() < 1e-15);
            assert!((state.second[index] - 0.001999 * direction * direction).abs() < 1e-15);
        }
    }

    #[test]
    fn finite_world_returns_and_clipping_use_frozen_behavior() {
        let worlds = crate::worlds() as usize;
        let samples = transitions();
        let mut observations = vec![0.0; samples * FEATURES];
        let mut rewards = vec![0.0; samples];
        let mut noise = vec![0.0; samples * ACTIONS];
        let mut behavior = [0.0; PARAMETERS];
        let sample = samples - worlds - 1;
        observations[sample * FEATURES] = 1.0;
        observations[(sample + worlds) * FEATURES] = 2.0;
        noise[sample * ACTIONS] = 1.0;
        rewards[sample + worlds] = 3.0;
        if worlds > 1 {
            rewards[sample + 1] = -10.0;
        }
        behavior[CRITIC] = 0.5;
        let rollout = Rollout {
            observations: &observations,
            rewards: &rewards,
            noise: &noise,
            behavior: &behavior,
        };
        let targets = rollout.targets();
        let target = targets[sample];
        assert_eq!(targets[sample + worlds].advantage, 2.0);
        assert_eq!(target.advantage, 0.99 - 0.5 + 0.99 * 0.95 * 2.0);
        assert_eq!(target.value, target.advantage + 0.5);
        let mut current = behavior;
        current[0] = 0.025; // ratio exp(0.375) exceeds the positive-advantage limit
        current[CRITIC] = 0.9; // clipped critic has the larger error
        let clipped = rollout.slopes(sample, &current, target);
        assert_eq!(clipped, [0.0; ACTIONS + 1]);
        current[0] = -0.025;
        let negative = Target {
            advantage: -1.0,
            ..target
        };
        assert_eq!(rollout.slopes(sample, &current, negative)[0], 0.0);
        let initial = rollout.slopes(sample, &behavior, target);
        assert_eq!(initial[0], -target.advantage / SIGMA);
        assert_eq!(initial[ACTIONS], 2.0 * (0.5 - target.value));
    }
}
