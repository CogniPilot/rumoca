// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{mass, shapes};

use anyhow::{Context, Result, ensure};
use glam::{DQuat, DVec3};
use rumoca_import_robot::{
    assembly::{Link, Pose},
    literal::constant,
};
use std::collections::BTreeMap;

pub(super) const LINKS: [&str; 30] = [
    "pelvis_link",
    "left_hip_pitch_Link",
    "left_hip_roll_Link",
    "left_hip_yaw_Link",
    "left_knee_Link",
    "left_ankle_pitch_Link",
    "left_ankle_roll_Link",
    "right_hip_pitch_Link",
    "right_hip_roll_Link",
    "right_hip_yaw_Link",
    "right_knee_Link",
    "right_ankle_pitch_Link",
    "right_ankle_roll_Link",
    "waist_yaw_Link",
    "waist_roll_Link",
    "torso_Link",
    "left_shoulder_pitch_Link",
    "left_shoulder_roll_Link",
    "left_shoulder_yaw_Link",
    "left_elbow_Link",
    "left_wrist_roll_Link",
    "left_wrist_pitch_Link",
    "left_wrist_yaw_Link",
    "right_shoulder_pitch_Link",
    "right_shoulder_roll_Link",
    "right_shoulder_yaw_Link",
    "right_elbow_Link",
    "right_wrist_roll_Link",
    "right_wrist_pitch_Link",
    "right_wrist_yaw_Link",
];
pub(super) const PARENT: [usize; 30] = [
    0, 0, 1, 2, 3, 4, 5, 0, 7, 8, 9, 10, 11, 0, 13, 14, 15, 16, 17, 18, 19, 20, 21, 15, 23, 24, 25,
    26, 27, 28,
];

pub(super) struct Hinge {
    pub neutral: f64,
    pub mount: Pose,
    pub axis: DVec3,
    pub range: [f64; 2],
    pub effort: f64,
    pub damping: f64,
    pub armature: f64,
}

pub(super) struct Plant {
    pub(super) bodies: [mass::Composite; 30],
    pub(super) hinges: Vec<Hinge>,
    pub(super) attached: BTreeMap<String, (usize, Pose)>,
    pub(super) capsules: Vec<shapes::Capsule>,
}

impl Plant {
    pub(super) fn new(links: &[Link]) -> Result<Self> {
        let mut bodies = [mass::Composite::default(); 30];
        let mut attached = BTreeMap::<String, (usize, Pose)>::new();
        let mut hinges = Vec::new();
        for (i, name) in LINKS.iter().enumerate().skip(1) {
            let b = links
                .iter()
                .find(|b| &b.name == name)
                .context("missing carry body")?;
            ensure!(
                b.parent.as_deref() == Some(LINKS[PARENT[i]]),
                "unexpected parent for {name}"
            );
            let j = b.joint.as_ref().context("missing hinge")?;
            ensure!(
                j.pivot == DVec3::ZERO,
                "unexpected pivot {name} {:?} {}",
                j.pivot,
                j.position
            );
            let [lo, hi] = j.controller.as_ref().context("missing motor")?.effort;
            ensure!(lo == -hi && hi > 0. && hi < 1000., "invalid motor bounds");
            hinges.push(Hinge {
                neutral: j.position,
                mount: b.mount,
                axis: j.axis,
                range: j.range.context("missing limit")?,
                effort: hi,
                damping: j.damping,
                armature: j.armature,
            });
        }
        for b in links {
            let (owner, pose) = if let Some(i) = LINKS.iter().position(|&n| n == b.name) {
                (i, Pose::IDENTITY)
            } else {
                // Lock the two head axes and finger chains at the source zero pose.
                let &(i, parent) = attached
                    .get(b.parent.as_ref().context("additional root")?)
                    .context("missing parent")?;
                ensure!(
                    matches!(i, 15 | 22 | 29),
                    "unexpected welded body {}",
                    b.name
                );
                (i, parent.then(b.mount))
            };
            attached.insert(b.name.clone(), (owner, pose));
            bodies[owner].add(b.mass.as_ref().context("missing inertial")?, pose)?;
        }
        let capsules = shapes::layout(links)?;
        println!(
            "AgiBot A3 Ultra: {} links, 29 active hinges, {:.4} kg",
            links.len(),
            bodies.iter().map(|b| b.kg).sum::<f64>()
        );
        Ok(Self {
            bodies,
            hinges,
            attached,
            capsules,
        })
    }

    pub(super) fn forward(&self, root: Pose, q: &[f64]) -> [Pose; 30] {
        let mut frame = [root; 30];
        for (i, h) in self.hinges.iter().enumerate() {
            let mut p = frame[PARENT[i + 1]].then(h.mount);
            p.rotation = (p.rotation * DQuat::from_axis_angle(h.axis, q[i])).normalize();
            frame[i + 1] = p;
        }
        frame
    }

    pub(super) fn modelica(&self) -> Result<String> {
        let mut text = String::from(
            "// Derived from AGIBOT A3 Ultra P1 under MulanPSL-2.0.\npackage A3CarryPlant\n",
        );
        let s = &mut text;
        let j = &self.hinges;
        constant(
            s,
            "neutral",
            &j.iter().map(|h| h.neutral).collect::<Vec<_>>(),
        )?;
        constant(
            s,
            "offset",
            &j.iter()
                .map(|h| h.mount.position.to_array())
                .collect::<Vec<_>>(),
        )?;
        constant(
            s,
            "mountOrientation",
            &j.iter().map(|h| h.mount.quaternion()).collect::<Vec<_>>(),
        )?;
        constant(
            s,
            "axis",
            &j.iter().map(|h| h.axis.to_array()).collect::<Vec<_>>(),
        )?;
        constant(
            s,
            "jointRange",
            &j.iter().map(|h| h.range).collect::<Vec<_>>(),
        )?;
        constant(
            s,
            "effortLimit",
            &j.iter().map(|h| h.effort).collect::<Vec<_>>(),
        )?;
        constant(
            s,
            "damping",
            &j.iter().map(|h| h.damping).collect::<Vec<_>>(),
        )?;
        constant(
            s,
            "armature",
            &j.iter().map(|h| h.armature).collect::<Vec<_>>(),
        )?;
        mass::emit(self, s)?;
        shapes::emit(&self.capsules, s)?;
        text.push_str("end A3CarryPlant;\n");
        Ok(text)
    }
}
