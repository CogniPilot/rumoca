// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Reduce the pinned P1 robot for the two-leg, two-arm carry deployment.
//! Author the physical data once for both the forward and adjoint programs.
mod mass;
mod motion;
mod plant;
mod shapes;
mod visual;
use anyhow::{Context, Result, ensure};
use clap::Parser;
use plant::Plant;
use plant::{LINKS, PARENT};
use rumoca_import_mjcf::xml::parse_mjcf;
use sha2::{Digest, Sha256};
use std::{fs, path::PathBuf};

#[derive(Parser)]
struct Args {
    mjcf: PathBuf,
    output: PathBuf,
    #[arg(long)]
    poses: Option<PathBuf>,
    #[arg(long)]
    meshes: Option<PathBuf>,
}

fn main() -> Result<()> {
    let args = Args::parse();
    let text = fs::read_to_string(&args.mjcf)?;
    ensure!(
        format!("{:x}", Sha256::digest(text.as_bytes()))
            == "0ee7c21aa48849fc4deefd405a1c311a3479715781670dc4d7c1ac12f7c51c6b",
        "expected AGIBOT Ultra P1 a3_ultra_t3d0.xml"
    );
    // The carry deployment supplies its own floor and contact materials.
    let scene =
        parse_mjcf(&text.replace(r#"<include file="../../terrain/mujoco/flat.xml" />"#, ""))?;
    ensure!(
        !scene.fixed_base && scene.links.len() == 64,
        "wrong P1 assembly"
    );
    let plant = Plant::new(&scene.links)?;
    fs::create_dir_all(&args.output)?;
    let data = plant
        .modelica()
        .context("reduce AGIBOT to carry coordinates")?;
    fs::write(args.output.join("A3CarryPlant.mo"), data)?;
    if let Some(path) = args.poses {
        motion::retarget(&plant, &path, &args.output.join("qpos.bin"))?;
    }
    if let Some(dir) = args.meshes {
        visual::export(&plant, &scene.links, &dir, &args.output)?;
    }
    Ok(())
}
