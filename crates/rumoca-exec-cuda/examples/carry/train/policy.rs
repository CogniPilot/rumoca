// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Actor shape shared by encoding, decoding and checkpoint validation.

use super::{GOALS, HISTORY, Network, Result};
use crate::training_cost::actor::{Actor, FILE, Ports};
use std::{fs, io::ErrorKind, path::Path};

const LATENT: u32 = Ports::carry().latent;
const REFERENCE: [u32; 4] = [2048, 1024, 512, 256];

#[derive(clap::Args, Debug)]
pub(super) struct Shape {
    /// Hidden layers of both actor stacks, in forward order.
    #[arg(long, value_delimiter = ',', default_values_t = REFERENCE, value_parser = clap::value_parser!(u32).range(1..))]
    actor_hidden: Vec<u32>,
}

impl Shape {
    pub(super) fn network(&self, rows: u32) -> Result<Network> {
        if self.actor_hidden.is_empty() {
            return Err("expected a hidden layer in both actor stacks".into());
        }
        let dims = |inputs, outputs| {
            let mut widths = vec![inputs];
            widths.extend_from_slice(&self.actor_hidden);
            widths.push(outputs);
            widths
        };
        let actor = Network::new(&dims(GOALS, LATENT), &dims(HISTORY + LATENT, 29))?;
        actor.check(rows, rows)?;
        Ok(actor)
    }

    fn manifest(&self) -> Actor {
        Actor {
            actor_hidden: self.actor_hidden.clone(),
            ports: Ports::carry(),
        }
    }

    pub(super) fn save(&self, output: &Path) -> Result<()> {
        fs::write(output.join(FILE), toml::to_string(&self.manifest())?)?;
        Ok(())
    }

    pub(super) fn validate(&self, checkpoint: Option<&Path>) -> Result<()> {
        let Some(path) = checkpoint else {
            return Ok(());
        };
        let actual = match fs::read_to_string(path.with_file_name(FILE)) {
            Ok(text) => Some(text),
            Err(e) if e.kind() == ErrorKind::NotFound => None,
            Err(e) => return Err(e.into()),
        };
        self.match_shape(actual.as_deref())
    }

    fn match_shape(&self, metadata: Option<&str>) -> Result<()> {
        // Legacy flat weights have no header and used only the original actor.
        let matches = match metadata {
            Some(text) => toml::from_str::<Actor>(text)? == self.manifest(),
            None => self.actor_hidden == REFERENCE,
        };
        if !matches {
            return Err(
                "checkpoint actor shape differs from --actor-hidden or lacks actor-shape.toml"
                    .into(),
            );
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn legacy_weights_are_for_the_reference_shape_only() -> Result<()> {
        let reference = Shape {
            actor_hidden: REFERENCE.to_vec(),
        };
        let small = Shape {
            actor_hidden: vec![512, 256, 128],
        };
        let meta = toml::to_string(&small.manifest())?;
        assert!(meta.contains("[ports]"));
        small.match_shape(Some("actor_hidden = [512, 256, 128]"))?;
        let mut changed = small.manifest();
        changed.ports.latent += 1;
        assert!(
            small
                .match_shape(Some(&toml::to_string(&changed)?))
                .is_err()
        );
        reference.match_shape(None)?;
        small.match_shape(Some(&meta))?;
        assert!(small.match_shape(None).is_err());
        assert!(reference.match_shape(Some(&meta)).is_err());
        assert!(small.match_shape(Some("bad = true")).is_err());
        assert!(small.network(16384).is_ok());
        Ok(())
    }

    #[test]
    fn validate_shapes_before_allocating_weights() {
        for hidden in [
            vec![],
            vec![0],
            vec![u32::MAX],
            vec![65536, 65536],
            vec![131072],
        ] {
            assert!(
                Shape {
                    actor_hidden: hidden
                }
                .network(16384)
                .is_err()
            );
        }
    }
}
