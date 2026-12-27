// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Explicit policy ablations. The original training recipe stays pinned.

use anyhow::{Result, ensure};
use serde::Deserialize;
use std::{collections::BTreeMap, process::Command};

#[derive(clap::Args, Clone, Debug, Default, Eq, PartialEq)]
pub(super) struct Trial {
    /// Experiment only. Comma-separated hidden widths for both goal encoder and action decoder.
    #[arg(long, value_delimiter = ',', value_parser = clap::value_parser!(u32).range(1..))]
    actor_hidden: Vec<u32>,
    /// Experiment only. Sample this many training rows per action regression step.
    #[arg(long, value_parser = clap::value_parser!(u32).range(1..))]
    target_batch: Option<u32>,
    /// Experiment only. Fit the sampled action targets for this many optimizer steps.
    #[arg(long, value_parser = clap::value_parser!(u32).range(1..))]
    target_steps: Option<u32>,
}

type Fields = BTreeMap<(&'static str, &'static str), (String, &'static str)>;

impl Trial {
    pub(super) fn modified(&self) -> bool {
        self != &Self::default()
    }

    pub(super) fn fields(&self) -> Fields {
        let mut fields = BTreeMap::new();
        if !self.actor_hidden.is_empty() {
            fields.insert(
                ("[learner.actor]", "hidden"),
                (format!("{:?}", self.actor_hidden), "[2048, 1024, 512, 256]"),
            );
        }
        for (key, value, baseline) in [
            ("batch", self.target_batch, "16384"),
            ("steps", self.target_steps, "8"),
        ] {
            if let Some(value) = value {
                fields.insert(("[learner.targets]", key), (value.to_string(), baseline));
            }
        }
        fields
    }

    pub(super) fn verify_policy(&self, spec: &str) -> Result<()> {
        #[derive(Deserialize)]
        struct Policy {
            network: Network,
        }
        #[derive(Deserialize)]
        struct Network {
            hidden: Vec<u32>,
            family: String,
            hist_dim: u32,
            goal_dim: u32,
            action_dim: u32,
            latent: u32,
            precision: String,
            activation: String,
        }
        let Policy { network: n } = serde_json::from_str(spec)?;
        ensure!(
            n.hidden == self.widths()
                && n.family == "enc_dec"
                && n.hist_dim == 930
                && n.goal_dim == 8
                && n.action_dim == 29
                && n.latent == 32
                && n.precision == "bf16x"
                && n.activation == "elu",
            "wrong deployed G1 policy"
        );
        Ok(())
    }

    pub(super) fn widths(&self) -> &[u32] {
        if self.actor_hidden.is_empty() {
            &[2048, 1024, 512, 256]
        } else {
            &self.actor_hidden
        }
    }

    pub(super) fn fit_shape(&self) -> (u64, u64) {
        (
            u64::from(self.target_steps.unwrap_or(8)),
            u64::from(self.target_batch.unwrap_or(16_384)),
        )
    }

    pub(super) fn describe(&self) {
        if self.modified() {
            println!("Policy experiment. Compare time to walking, learner work differs.");
            for ((section, key), (value, baseline)) in self.fields() {
                println!("{section} {key} = {value} (reference {baseline})");
            }
        }
    }

    pub(super) fn configure(&self, cmd: &mut Command) {
        for ((section, key), (value, _)) in self.fields() {
            let path = &section[1..section.len() - 1];
            cmd.arg(format!("{path}.{key}={value}"));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn launch_and_report_share_the_same_overrides() {
        let mut cmd = Command::new("unused");
        Trial::default().configure(&mut cmd);
        assert_eq!(cmd.get_args().len(), 0);
        let smaller = Trial {
            actor_hidden: vec![512, 256, 128],
            target_batch: Some(8192),
            target_steps: Some(6),
        };
        smaller.configure(&mut cmd);
        assert!(cmd.get_args().eq([
            "learner.actor.hidden=[512, 256, 128]",
            "learner.targets.batch=8192",
            "learner.targets.steps=6",
        ]));
        let live = r#"{"network":{"family":"enc_dec","hist_dim":930,"goal_dim":8,
            "action_dim":29,"latent":32,"precision":"bf16x","activation":"elu",
            "hidden":[512,256,128]}}"#;
        assert!(smaller.verify_policy(live).is_ok());
        assert!(Trial::default().verify_policy(live).is_err());
        assert!(
            smaller
                .verify_policy(&live.replace("bf16x", "fp32"))
                .is_err()
        );
    }
}
