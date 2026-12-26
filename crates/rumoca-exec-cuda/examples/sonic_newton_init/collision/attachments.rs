// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind the four SONIC 089 sites and two lights to the live rigid body frames.

use super::{Arg, BODIES, Buffers, CUdeviceptr, Kernel, Result, Source, bind, resident};
use crate::world_count;

const SITES: usize = 4;
const LIGHTS: usize = 2;
const OUTPUTS: [(&str, usize); 4] = [
    ("site_xpos", SITES * 3),
    ("site_xquat", SITES * 4),
    ("light_xpos", LIGHTS * 3),
    ("light_xdir", LIGHTS * 3),
];

pub(super) struct Attachments {
    pub(super) sites: Kernel,
    pub(super) lights: Kernel,
    pub(super) outputs: [(&'static str, CUdeviceptr, usize); 4],
}

fn check_topology(sites: &[i32], lights: &[i32], modes: &[i32], targets: &[i32]) -> Result<()> {
    let valid = |body: i32| (0..BODIES as i32).contains(&body);
    if sites.iter().chain(lights).any(|&body| !valid(body)) {
        return Err("invalid attachment body".into());
    }
    if !matches!(modes, [0, 4] | [4, 0]) || targets.len() != LIGHTS {
        return Err("expected one fixed and one center-tracking light".into());
    }
    for (&mode, &target) in modes.iter().zip(targets) {
        match mode {
            0 => (),
            4 if valid(target) => (),
            _ => {
                return Err(
                    "expected a fixed or target-body-center light with a valid target".into(),
                );
            }
        }
    }
    Ok(())
}

pub(super) fn prepare(source: &Source<'_>, buffers: &mut Buffers) -> Result<Option<Attachments>> {
    // Older captures exported only geometry frames.
    if !source.root.join("site_bodyid.bin").is_file() {
        for entry in std::fs::read_dir(source.root)? {
            let path = entry?.path();
            let name = path
                .file_name()
                .and_then(|n| n.to_str())
                .unwrap_or_default();
            let field = name.strip_prefix("batch_").unwrap_or(name);
            if field.ends_with(".bin")
                && (field.starts_with("site_") || field.starts_with("light_"))
            {
                return Err("incomplete attachment fixture, missing site_bodyid.bin".into());
            }
        }
        return Ok(None);
    }
    for (name, count) in [
        ("site_pos", SITES * 3),
        ("site_quat", SITES * 4),
        ("light_pos", LIGHTS * 3),
        ("light_dir", LIGHTS * 3),
    ] {
        resident::load_constants(source.device, source.root, &[(name, count)], buffers)?;
    }
    let mut indices = |name, count| -> Result<Vec<i32>> {
        let words = source.words(name, count)?;
        buffers.bind(name, source.upload(&words, 0)?)?;
        Ok(words.into_iter().map(i32::from_le_bytes).collect())
    };
    check_topology(
        &indices("site_bodyid", SITES)?,
        &indices("light_bodyid", LIGHTS)?,
        &indices("light_mode", LIGHTS)?,
        &indices("light_targetbodyid", LIGHTS)?,
    )?;
    for (name, width) in OUTPUTS {
        buffers.bind(name, source.output(width * world_count())?)?;
    }
    let frame = |entry, items, fields: &[&str]| {
        let mut args: Vec<_> = fields
            .iter()
            .map(|field| Arg::Address(buffers[field]))
            .collect();
        args.extend([Arg::Unsigned(items as u32), Arg::Unsigned(BODIES as u32)]);
        let stage = resident::kernel(world_count(), "geometry", entry, items, args);
        bind(source, stage, &[])
    };
    let sites = frame(
        "SonicResidentSiteFrame",
        SITES,
        &[
            "site_bodyid",
            "site_pos",
            "site_quat",
            "xpos",
            "xquat",
            "site_xpos",
            "site_xquat",
        ],
    )?;
    let lights = frame(
        "SonicResidentLightFrame",
        LIGHTS,
        &[
            "light_mode",
            "light_bodyid",
            "light_targetbodyid",
            "light_pos",
            "light_dir",
            "xpos",
            "xquat",
            "subtree_com",
            "light_xpos",
            "light_xdir",
        ],
    )?;
    Ok(Some(Attachments {
        sites,
        lights,
        outputs: OUTPUTS.map(|(name, width)| (name, buffers[name], width)),
    }))
}

#[cfg(test)]
mod tests {
    use super::{BODIES, check_topology};

    #[test]
    fn only_tracking_lights_require_a_target() {
        assert!(check_topology(&[1], &[0, 0], &[0, 4], &[-1, 1]).is_ok());
        assert!(check_topology(&[1], &[0, 0], &[4, 0], &[1, -1]).is_ok());
        for modes in [[0, 0], [4, 4]] {
            assert!(check_topology(&[1], &[0, 0], &modes, &[1, 1]).is_err());
        }
        for (mode, target) in [(4, -1), (4, BODIES as i32), (3, 1), (1, 0)] {
            assert!(check_topology(&[1], &[0, 0], &[0, mode], &[-1, target]).is_err());
        }
        assert!(check_topology(&[-1], &[0], &[0], &[-1]).is_err());
        assert!(check_topology(&[1], &[BODIES as i32], &[0], &[-1]).is_err());
    }
}
