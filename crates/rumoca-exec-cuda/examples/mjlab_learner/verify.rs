// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Read captured RSL-RL tensors and compare native network stages.

use super::{EPOCHS, INPUTS, Layout, MINIBATCHES, Result, STEPS};
use std::{collections::BTreeMap, fs, io::Read, path::Path};

const ACTOR_CALLS: usize = STEPS + EPOCHS * MINIBATCHES;

fn bytes(path: &Path, size: usize) -> Result<Vec<u8>> {
    let file = fs::File::open(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let mut data = Vec::new();
    file.take(size as u64 + 1).read_to_end(&mut data)?;
    if data.len() != size {
        return Err(format!("{}: expected exactly {size} bytes", path.display()).into());
    }
    Ok(data)
}

pub(super) fn is_pollen(root: &Path) -> Result<bool> {
    let path = root.join("pollen_3750.txt");
    if !path.try_exists()? {
        return Ok(false);
    }
    let expected = b"4.1.0\n";
    if bytes(&path, expected.len())?.as_slice() != expected {
        return Err(format!("{}: expected Pollen 3750 on Warp 4.1.0", path.display()).into());
    }
    Ok(true)
}

pub(super) fn worlds(root: &Path) -> Result<usize> {
    let marker = bytes(&root.join("worlds.bin"), 4)?;
    let count = u32::from_le_bytes(marker.as_slice().try_into()?) as usize;
    if !(4..=32).contains(&count) {
        return Err(format!("expected 4 to 32 captured worlds, found {count}").into());
    }
    // The critic has an extra bootstrap call before the 5 × 4 PPO minibatches.
    for (network, calls) in [("actor", ACTOR_CALLS), ("critic", ACTOR_CALLS + 1)] {
        let dir = root.join(network);
        let mut found = 0;
        for entry in fs::read_dir(&dir)? {
            let entry = entry?;
            if !entry.file_type()?.is_dir() {
                return Err(format!("expected call directory {}", entry.path().display()).into());
            }
            found += 1;
        }
        if found != calls || (0..calls).any(|i| !dir.join(format!("{i:03}")).is_dir()) {
            return Err(format!("expected {calls} consecutive {network} calls from 000").into());
        }
    }
    Ok(count)
}

pub(super) fn load(dir: &Path, name: &str, count: usize) -> Result<Vec<f32>> {
    let path = dir.join(format!("{name}.bin"));
    let size = count.checked_mul(4).ok_or("policy tensor size overflow")?;
    let data = bytes(&path, size)?;
    let values: Vec<_> = data
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect();
    if let Some(index) = values.iter().position(|x| !x.is_finite()) {
        return Err(format!("{}: nonfinite reference at {index}", path.display()).into());
    }
    Ok(values)
}

#[derive(Default)]
struct Layer {
    sizes: Vec<usize>,
    exact: usize,
    max_abs: f64,
    first: Option<String>,
}

impl Layer {
    fn check_layout(&self, name: &str, width: u32, worlds: usize, bootstrap: usize) -> Result<()> {
        let calls = ACTOR_CALLS + bootstrap;
        if self.sizes.len() != calls {
            return Err(
                format!("{name}: expected {calls} calls, found {}", self.sizes.len()).into(),
            );
        }
        let minibatch = worlds * STEPS / MINIBATCHES;
        for (call, &size) in self.sizes.iter().enumerate() {
            let rows = if call < STEPS + bootstrap {
                worlds
            } else {
                minibatch
            };
            let expected = rows * width as usize;
            if size != expected {
                return Err(format!(
                    "{name} call {call:03}: expected {expected} values, got {size}"
                )
                .into());
            }
        }
        Ok(())
    }
}

#[derive(Default)]
pub(super) struct Checks {
    layers: BTreeMap<String, Layer>,
}

impl Checks {
    pub(super) fn compare(&mut self, dir: &Path, name: &str, actual: &[f32]) -> Result<()> {
        if actual.is_empty() {
            return Err(format!("{}: empty {name} output", dir.display()).into());
        }
        if let Some(index) = actual.iter().position(|x| !x.is_finite()) {
            return Err(format!("{}: nonfinite {name} at {index}", dir.display()).into());
        }
        let expected = load(dir, name, actual.len())?;
        let layer = self.layers.entry(name.to_owned()).or_default();
        let call = format!("{:03}", layer.sizes.len());
        if dir.file_name().and_then(|s| s.to_str()) != Some(call.as_str()) {
            return Err(format!("{name}: expected call {call}, got {}", dir.display()).into());
        }
        layer.sizes.push(actual.len());
        for (index, (&value, reference)) in actual.iter().zip(expected).enumerate() {
            if value.to_bits() == reference.to_bits() {
                layer.exact += 1;
                continue;
            }
            let error = (f64::from(value) - f64::from(reference)).abs();
            layer.max_abs = layer.max_abs.max(error);
            layer.first.get_or_insert_with(|| {
                format!(
                    "{}[{index}] expected={reference:?} actual={value:?}",
                    dir.display()
                )
            });
        }
        Ok(())
    }

    pub(super) fn finish(self, worlds: usize, outputs: u32) -> Result<()> {
        self.finish_with_features(worlds, INPUTS[0], outputs)
    }

    pub(super) fn finish_split(self, worlds: usize, layout: Layout, outputs: u32) -> Result<()> {
        if !layout.per_step() || !(4..=32).contains(&worlds) {
            return Err("expected a per-step observation capture".into());
        }
        let features = if outputs == 1 {
            layout.critic
        } else if outputs == layout.actions {
            layout.actor
        } else {
            return Err("network output and captured action widths disagree".into());
        };
        self.finish_stages(worlds, features, outputs)
    }

    pub(super) fn finish_with_features(
        self,
        worlds: usize,
        features: u32,
        outputs: u32,
    ) -> Result<()> {
        if !(4..=32).contains(&worlds)
            || !matches!((features, outputs), (32, 1 | 29) | (61, 14) | (76, 1))
        {
            return Err("expected 4 to 32 worlds and a pinned actor or critic shape".into());
        }
        self.finish_stages(worlds, features, outputs)
    }

    fn finish_stages(self, worlds: usize, features: u32, outputs: u32) -> Result<()> {
        let stages = [
            ("normalized", features),
            ("affine0", INPUTS[1]),
            ("elu0", INPUTS[1]),
            ("affine1", INPUTS[2]),
            ("elu1", INPUTS[2]),
            ("affine2", INPUTS[3]),
            ("elu2", INPUTS[3]),
            ("affine3", outputs),
        ];
        if self.layers.len() != stages.len() {
            return Err(
                format!("expected eight policy stages, found {}", self.layers.len()).into(),
            );
        }
        let bootstrap = usize::from(outputs == 1);
        let calls = ACTOR_CALLS + bootstrap;
        let mut exact = 0;
        let mut total = 0;
        for (name, width) in stages {
            let layer = self
                .layers
                .get(name)
                .ok_or_else(|| format!("missing policy stage {name}"))?;
            layer.check_layout(name, width, worlds, bootstrap)?;
            let stage_total = layer.sizes.iter().sum::<usize>();
            exact += layer.exact;
            total += stage_total;
            println!(
                "{name} calls={calls} bitwise={}/{stage_total} max_abs={:.8e} first={}",
                layer.exact,
                layer.max_abs,
                layer.first.as_deref().unwrap_or("none")
            );
        }
        println!("policy bitwise={exact}/{total}");
        if exact != total {
            return Err(format!("{} policy values differ bitwise", total - exact).into());
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{env, process};

    fn fixture(name: &str, test: impl FnOnce(&Path) -> Result<()>) -> Result<()> {
        let root = env::temp_dir().join(format!("rumoca-mjlab-{name}-{}", process::id()));
        fs::create_dir(&root)?;
        let result = test(&root);
        fs::remove_dir_all(root)?;
        result
    }

    #[test]
    fn requires_complete_contiguous_capture() -> Result<()> {
        fixture("calls", |root| {
            let marker = root.join("worlds.bin");
            for (network, calls) in [("actor", 44), ("critic", 45)] {
                for call in 0..calls {
                    fs::create_dir_all(root.join(network).join(format!("{call:03}")))?;
                }
            }
            assert!(worlds(root).is_err());
            fs::write(&marker, 33u32.to_le_bytes())?;
            assert!(worlds(root).is_err());
            fs::write(&marker, 4u32.to_le_bytes())?;
            assert_eq!(worlds(root)?, 4);
            fs::create_dir(root.join("actor/044"))?;
            assert!(worlds(root).is_err());
            fs::remove_dir(root.join("actor/001"))?;
            assert!(worlds(root).is_err());
            Ok(())
        })
    }

    #[test]
    fn validates_finite_little_endian_tensors() -> Result<()> {
        fixture("values", |dir| {
            let path = dir.join("x.bin");
            fs::write(&path, [0, 0, 128, 63])?;
            assert_eq!(load(dir, "x", 1)?, [1.0]);
            assert!(load(dir, "x", 2).is_err());
            assert!(load(dir, "x", usize::MAX).is_err());
            fs::write(&path, [0u8; 5])?;
            assert!(load(dir, "x", 1).is_err());
            fs::write(&path, f32::INFINITY.to_le_bytes())?;
            assert!(load(dir, "x", 1).is_err());
            Ok(())
        })
    }

    #[test]
    fn bitwise_gate_includes_signed_zero_and_remembers_first_call() -> Result<()> {
        fixture("checks", |root| {
            let mut checks = Checks::default();
            for (call, value) in [("000", -0.0), ("001", 1.5)] {
                let dir = root.join(call);
                fs::create_dir(&dir)?;
                fs::write(dir.join("elu0.bin"), [0u8; 8])?;
                assert!(checks.compare(&dir, "elu0", &[f32::NAN; 2]).is_err());
                checks.compare(&dir, "elu0", &[0.0, value])?;
                assert!(checks.compare(&dir, "elu0", &[0.0; 2]).is_err());
            }
            let layer = &checks.layers["elu0"];
            assert_eq!(layer.sizes, [2, 2]);
            assert_eq!(layer.exact, 2);
            assert_eq!(layer.max_abs, 1.5);
            assert!(layer.first.as_ref().unwrap().contains("000[1]"));
            Ok(())
        })
    }

    fn complete(outputs: u32) -> Checks {
        complete_width(32, outputs)
    }

    fn complete_width(features: usize, outputs: u32) -> Checks {
        let mut checks = Checks::default();
        let rollout = if outputs == 1 { 25 } else { 24 };
        for (name, width) in [
            ("normalized", features),
            ("affine0", 512),
            ("elu0", 512),
            ("affine1", 256),
            ("elu1", 256),
            ("affine2", 128),
            ("elu2", 128),
            ("affine3", outputs as usize),
        ] {
            let layer = checks.layers.entry(name.to_owned()).or_default();
            layer.sizes = vec![4 * width; rollout];
            layer.sizes.extend([24 * width; 20]);
            layer.exact = layer.sizes.iter().sum();
        }
        checks
    }

    #[test]
    fn pollen_marker_pins_the_warp_release() -> Result<()> {
        fixture("pollen", |root| {
            assert!(!is_pollen(root)?);
            let marker = root.join("pollen_3750.txt");
            fs::write(&marker, b"4.2.0\n")?;
            assert!(is_pollen(root).is_err());
            fs::write(&marker, b"4.1.0\n")?;
            assert!(is_pollen(root)?);
            Ok(())
        })
    }

    #[test]
    fn pollen_shapes_require_the_matching_rollout_and_minibatch_widths() -> Result<()> {
        for (width, outputs) in [(61, 14), (76, 1)] {
            complete_width(width as usize, outputs).finish_with_features(4, width, outputs)?;
            assert!(
                complete(outputs)
                    .finish_with_features(4, width, outputs)
                    .is_err()
            );
            assert!(
                complete_width(width as usize, outputs)
                    .finish(4, outputs)
                    .is_err()
            );
        }
        assert!(
            complete_width(61, 1)
                .finish_with_features(4, 61, 1)
                .is_err()
        );
        Ok(())
    }

    #[test]
    fn per_step_capture_requires_distinct_actor_and_critic_inputs() -> Result<()> {
        let layout = Layout::split("65 80 15")?;
        complete_width(65, 15).finish_split(4, layout, 15)?;
        complete_width(80, 1).finish_split(4, layout, 1)?;
        assert!(complete_width(65, 1).finish_split(4, layout, 1).is_err());
        assert!(complete_width(65, 29).finish_split(4, layout, 29).is_err());
        Ok(())
    }

    #[test]
    fn requires_all_stages_and_bitwise_equality() -> Result<()> {
        assert!(Checks::default().finish(4, 29).is_err());
        for outputs in [1, 29] {
            complete(outputs).finish(4, outputs)?;
            let mut partial = complete(outputs);
            partial.layers.remove("normalized");
            assert!(partial.finish(4, outputs).is_err());
            let mut different = complete(outputs);
            different.layers.get_mut("affine3").unwrap().exact -= 1;
            assert!(different.finish(4, outputs).is_err());
        }
        assert!(complete(7).finish(4, 7).is_err());
        Ok(())
    }

    #[test]
    fn rejects_wrong_counts_even_if_totals_match() {
        let mut actor = complete(29);
        actor.layers.get_mut("elu2").unwrap().sizes.swap(23, 24);
        assert!(actor.finish(4, 29).is_err());
        let mut critic = complete(1);
        let sizes = &mut critic.layers.get_mut("affine3").unwrap().sizes;
        sizes.pop();
        sizes[0] += 24;
        assert!(critic.finish(4, 1).is_err());
    }
}
