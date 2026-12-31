// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shared browser workflows.
use crate::{lab_training, repo_root};
use anyhow::Result;
use clap::{Args, Subcommand};
use xtask::web_assets;

#[derive(Debug, Args, Clone)]
pub(crate) struct WebArgs {
    #[command(subcommand)]
    pub(crate) command: WebCommand,
}

#[derive(Debug, Subcommand, Clone)]
pub(crate) enum WebCommand {
    /// Install npm dependencies if needed and rebuild packages/rumoca-web/vendor
    Build,
    /// Open the shared Rumoca Lab training host for installed Modelica tasks
    Train(Box<lab_training::Args>),
}

pub(crate) fn run(args: WebArgs) -> Result<()> {
    match args.command {
        WebCommand::Train(args) => lab_training::run(*args, &repo_root()),
        WebCommand::Build => {
            let vendor_dir = web_assets::build_web_vendor_assets(&repo_root())?;
            println!("Built web vendor assets: {}", vendor_dir.display());
            Ok(())
        }
    }
}
