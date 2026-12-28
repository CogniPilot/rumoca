// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Convert an isolated, regular MJCF stair flight into ENU collision solids.
//! Origin at the first riser, +x uphill. See MovingCompany/Resources/README.md.
use anyhow::{Context, Result, ensure};
use glam::{DQuat, DVec3};
use rumoca_import_mjcf::xml::parse_mjcf;
use rumoca_import_robot::assembly::Shape;
use std::{env, fs};

fn read_flight(xml: &str) -> Result<(usize, DVec3)> {
    let assembly = parse_mjcf(xml)?;
    ensure!(!assembly.report.has_errors(), "{:?}", assembly.report);
    let [link] = assembly.links.as_slice() else {
        anyhow::bail!("expected one fixed stair body")
    };
    ensure!(assembly.fixed_base && link.joint.is_none(), "moving stairs");
    let steps = &link.collisions;
    let first = &steps.first().context("empty flight")?.part;
    let Shape::Box(size) = first.shape else {
        anyhow::bail!("expected rectangular treads")
    };
    ensure!(size.min_element() > 0.0, "invalid tread size");
    let stride = DVec3::new(size.x, 0., size.z);
    for (i, step) in steps.iter().enumerate() {
        let Shape::Box(dims) = step.part.shape else {
            anyhow::bail!("non-box tread {i}")
        };
        let pose = step.part.pose;
        ensure!(
            pose.rotation.abs_diff_eq(DQuat::IDENTITY, 1e-9)
                && dims.abs_diff_eq(size, 1e-9)
                && pose
                    .position
                    .abs_diff_eq(first.pose.position + i as f64 * stride, 1e-9),
            "nonuniform flight at tread {i}"
        );
    }
    Ok((steps.len(), size))
}

fn main() -> Result<()> {
    let mut args = env::args().skip(1);
    let xml = fs::read_to_string(args.next().context("expected stairs.xml")?)?;
    let (count, dims) = read_flight(&xml)?;
    let run = args
        .next()
        .map(|s| s.parse())
        .transpose()?
        .unwrap_or(dims.x);
    ensure!(run.is_finite() && run > 0., "invalid tread depth");
    println!("within RumPakStd.Worlds.MovingCompany;");
    println!("package Flight \"Imported via rumoca-import-mjcf from Resources/Source/stairs.xml\"");
    println!("  constant Integer count={count};");
    println!("  constant Real steps[{count},7]={{");
    for i in 0..count {
        let half = [run, dims.y, (i + 1) as f64 * dims.z].map(|v| v / 2.);
        let [x, y, z] = half;
        let center = i as f64 * run + x;
        let end = if i + 1 == count { "};" } else { "," };
        println!("    {{{center:.6},0,{z:.6},{x:.6},{y:.6},{z:.6},0}}{end}");
    }
    println!("end Flight;");
    Ok(())
}
