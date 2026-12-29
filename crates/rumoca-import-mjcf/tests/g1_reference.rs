// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! The importer against the pinned G1 binary and the tables checked in for it.
#![cfg(feature = "g1-reference-tests")]

use anyhow::{Context, Result};
use rumoca_import_mjcf::{import, mjb::Model};
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, fs, path::Path};

/// Where `cargo xtask verify robot-import --g1-mjb` puts the pinned binary.
const PINNED_MODEL: &str = concat!(
    env!("CARGO_MANIFEST_DIR"),
    "/../../target/robot-import/g1_train.mjb"
);

fn tables(text: &str) -> Result<BTreeMap<&str, Vec<f64>>> {
    let mut result = BTreeMap::new();
    for field in text.split("  constant ").skip(1) {
        let (name, values) = field.split_once(" = ").context("expected constant")?;
        let data = values.split([';', '"']).next().unwrap();
        let values = data
            .split([',', '{', '}'])
            .map(str::trim)
            .filter(|s| !s.is_empty())
            .map(str::parse)
            .collect::<Result<Vec<_>, _>>()?;
        assert!(result.insert(name, values).is_none());
    }
    Ok(result)
}

#[test]
fn g1_matches_reference_tables() -> Result<()> {
    let path = Path::new(PINNED_MODEL);
    let bytes = fs::read(path).with_context(|| {
        format!("{PINNED_MODEL}: run `cargo xtask verify robot-import --g1-mjb <file>`")
    })?;
    assert_eq!(
        format!("{:x}", Sha256::digest(&bytes)),
        "757b0997d992073b645732a1daaeab92587f00e29691b93aa76094a3f02ef379"
    );
    let model = Model::read(&bytes)?;
    let robot = model.assembly()?;
    assert_eq!(robot.links.len(), 30);
    assert_eq!(
        robot.links.iter().filter_map(|l| l.joint.as_ref()).count(),
        29
    );
    assert_eq!(
        robot
            .links
            .iter()
            .map(|l| l.collisions.len())
            .sum::<usize>(),
        33
    );
    assert!(robot.training_data.is_some());
    let package = import(path, "G1", &Default::default())?;
    let channels = &package.report.sensor_channels;
    assert_eq!(channels.len(), 14);
    let mut first = 1;
    for channel in channels {
        assert_eq!(channel.first, first);
        first += channel.width;
    }
    assert_eq!(first - 1, 44);
    assert_eq!(package.report.command_joints.len(), 29);
    let actual = model.training_data("RumPakStd.Entities.UnitreeG1.Data")?;
    let generated = tables(&actual)?;
    let reference = fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../modelica/packs/RumPakStd/Entities/UnitreeG1/Data.mo"
    ))?;
    let expected = tables(&reference)?;
    assert_eq!(generated.len(), expected.len());
    let mut worst = 0.0f64;
    let mut matched = 0;
    let mut total = 0;
    for (k, v) in &expected {
        let out = &generated[k];
        assert_eq!(v.len(), out.len(), "{k}");
        for (i, (&a, &b)) in v.iter().zip(out).enumerate() {
            let tol = if k.starts_with("Real inertia[") {
                1e-16
            } else {
                0.
            };
            assert!((a - b).abs() <= tol, "{k} scalar {i}: {a} != {b}");
            worst = worst.max((a - b).abs());
            matched += usize::from(a == b);
            total += 1;
        }
    }
    println!(
        "{} constants, {matched}/{total} exact, max absolute difference {worst:e}",
        expected.len()
    );
    assert_eq!(total, 4961);
    Ok(())
}
