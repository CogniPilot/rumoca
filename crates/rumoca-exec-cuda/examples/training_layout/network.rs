// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Cost rows correspond to hidden layers, excluding the latent and action heads.
use super::graph::{Layer, Source, Table};
pub(super) use crate::training_cost::actor::Ports;
use crate::{
    Result,
    training_cost::actor::{self, Actor},
};
use serde::{Deserialize, Serialize};

pub(super) fn read_actor(path: &std::path::Path) -> Result<Actor> {
    let file = path.join(actor::FILE);
    let text = std::fs::read_to_string(&file).map_err(|e| format!("{}: {e}", file.display()))?;
    Ok(toml::from_str(&text)?)
}

#[derive(Debug, Clone, Serialize, Deserialize, Eq, PartialEq)]
#[serde(deny_unknown_fields)]
pub(super) struct Shape {
    pub goals: u32,
    pub latent: u32,
    pub history: u32,
    pub encoder: Vec<u32>,
    pub decoder: Vec<u32>,
}

#[derive(Clone, Copy, Debug)]
pub(super) struct Hidden {
    pub index: usize,
    pub output: u32,
    pub input: u32,
    pub source: Source,
    pub splice: bool,
    pub persistent_bytes: u64,
}

impl Hidden {
    pub(super) fn bit(self) -> u64 {
        1_u64 << self.index
    }

    fn retained_bytes(width: u32, worlds: u32, horizon: u32) -> Result<u64> {
        // The current tick's storage exists for both implementations.
        let extra = horizon.checked_sub(1).ok_or("missing replay horizon")?;
        let bytes = u64::from(width) * size_of::<u16>() as u64 + size_of::<[f32; 3]>() as u64;
        (u64::from(worlds) * u64::from(extra))
            .checked_mul(bytes)
            .ok_or_else(|| "activation tape overflow".into())
    }

    pub(super) fn price(self, keep_ns: u64, replay_ns: u64, restore_ns: u64) -> Layer {
        Layer {
            index: self.index,
            input: self.input,
            output: self.output,
            source: self.source,
            keep_ns,
            replay_ns,
            restore_ns,
            persistent_bytes: self.persistent_bytes,
        }
    }
}

#[derive(Debug)]
pub(super) struct Network {
    pub shape: Shape,
    pub hidden: Vec<Hidden>,
    pub starts: u64,
    pub masks: Vec<u64>,
}

impl Network {
    pub(super) fn successor(&self, i: usize) -> Option<&Hidden> {
        self.hidden
            .get(i + 1)
            .filter(|next| next.source == Source::Previous)
    }

    pub(super) fn validate(actor: &Actor, table: &Table<Shape>) -> Result<()> {
        let network = Self::new(
            actor.ports,
            &actor.actor_hidden,
            table.worlds,
            table.horizon,
        )?;
        if table.shape.as_ref() != Some(&network.shape) {
            return Err("activation prices do not match the recorded actor".into());
        }
        if network.hidden.len() != table.layers.len() {
            return Err("expected one price per actor hidden layer".into());
        }
        for (i, (&hidden, row)) in network.hidden.iter().zip(&table.layers).enumerate() {
            let boundary = network.successor(i).is_some();
            if hidden.price(row.keep_ns, row.replay_ns, row.restore_ns) != *row
                || boundary != (row.restore_ns != 0)
            {
                return Err(format!(
                    "price or storage layout differs for hidden layer {}",
                    hidden.index
                )
                .into());
            }
        }
        Ok(())
    }

    pub(super) fn new(
        ports: Ports,
        actor_hidden: &[u32],
        worlds: u32,
        horizon: u32,
    ) -> Result<Self> {
        if actor_hidden.is_empty()
            || actor_hidden.len() >= u64::BITS as usize / 2
            || [ports.goals, ports.latent, ports.history, worlds, horizon].contains(&0)
        {
            return Err("expected an addressable actor with positive dimensions".into());
        }
        let splice = ports
            .history
            .checked_add(ports.latent)
            .ok_or("splice width overflow")?;
        let shape = Shape {
            goals: ports.goals,
            history: ports.history,
            latent: ports.latent,
            encoder: actor_hidden.to_vec(),
            decoder: actor_hidden.to_vec(),
        };
        let mut net = Self {
            shape,
            hidden: Vec::new(),
            starts: 0,
            masks: Vec::new(),
        };
        let first = net.stack(0, ports.goals, actor_hidden, worlds, horizon)?;
        let second = net.stack(
            actor_hidden.len() + 1,
            splice,
            actor_hidden,
            worlds,
            horizon,
        )?;
        let (all, even) = (first.0 | second.0, first.1 | second.1);
        for mask in [0, all, even, all ^ even] {
            if !net.masks.contains(&mask) {
                net.masks.push(mask);
            }
        }
        Ok(net)
    }

    fn stack(
        &mut self,
        index: usize,
        mut input: u32,
        widths: &[u32],
        worlds: u32,
        horizon: u32,
    ) -> Result<(u64, u64)> {
        let (mut all, mut even) = (0, 0);
        for (j, &output) in widths.iter().enumerate() {
            if index + j >= u64::BITS as usize || output == 0 {
                return Err("unrepresentable actor layer".into());
            }
            let layer = Hidden {
                index: index + j,
                input,
                output,
                source: if j == 0 {
                    Source::Input
                } else {
                    Source::Previous
                },
                splice: index > 0 && j == 0,
                persistent_bytes: Hidden::retained_bytes(output, worlds, horizon)?,
            };
            if j == 0 {
                self.starts |= layer.bit();
            }
            if j % 2 == 0 {
                even |= layer.bit();
            }
            all |= layer.bit();
            self.hidden.push(layer);
            input = output;
        }
        Ok((all, even))
    }
}
