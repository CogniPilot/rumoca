// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::{
    SpatialInertia,
    assembly::{Assembly, Collision, Joint, Link, Part, Pose},
    coordinates::{self, Coordinates},
    report::Report,
};
use anyhow::{Context, Result, ensure};
use glam::{DQuat, DVec3};
use std::collections::{BTreeMap, BTreeSet};

/// Moving frames are parent first. The root retains its source frame.
/// A child frame is translated to the pivot of its incoming joint.
#[derive(Debug)]
pub(crate) struct Body {
    pub name: String,
    pub parent: usize,
    pub mount: Pose,
    pub inertia: SpatialInertia,
    pub visuals: Vec<Part>,
    pub collisions: Vec<Collision>,
    pub sources: Vec<String>,
}

#[derive(Debug)]
pub(crate) struct Tree {
    pub bodies: Vec<Body>,
    pub joints: Vec<Joint>,
    pub coordinates: Coordinates,
    pub frames: BTreeMap<String, (usize, Pose)>,
    pub closures: Vec<crate::closure::Bound>,
    pub sensors: crate::sensors::Suite,
}

fn ordered(links: &[Link]) -> Result<Vec<usize>> {
    let names: BTreeMap<_, _> = links
        .iter()
        .enumerate()
        .map(|(i, l)| (l.name.as_str(), i))
        .collect();
    ensure!(
        names.len() == links.len() && !names.contains_key(""),
        "each link needs a unique nonempty name"
    );
    let mut children = vec![Vec::new(); links.len()];
    let mut stack = Vec::new();
    for (i, link) in links.iter().enumerate() {
        if let Some(ref p) = link.parent {
            let parent = names
                .get(p.as_str())
                .with_context(|| format!("unknown parent {p} for {}", link.name))?;
            children[*parent].push(i);
        } else {
            stack.push(i);
        }
    }
    ensure!(stack.len() == 1, "expected one root, found {}", stack.len());
    let mut order = Vec::new();
    while let Some(i) = stack.pop() {
        order.push(i);
        stack.extend(children[i].iter().rev());
    }
    ensure!(
        order.len() == links.len(),
        "cyclic or disconnected link tree"
    );
    Ok(order)
}

impl Body {
    fn append(&mut self, link: &Link, frame: Pose) -> Result<()> {
        if let Some(ref m) = link.mass {
            let tensor = m.at(frame)?;
            for (out, value) in self
                .inertia
                .iter_mut()
                .flatten()
                .zip(tensor.iter().flatten())
            {
                *out += value;
            }
        }
        self.visuals
            .extend(link.visuals.iter().cloned().map(|mut p| {
                p.pose = frame.then(p.pose);
                p
            }));
        self.collisions
            .extend(link.collisions.iter().cloned().map(|mut p| {
                p.part.pose = frame.then(p.part.pose);
                p
            }));
        self.sources.push(link.name.clone());
        Ok(())
    }
}

fn joint_pivot(parent: usize, link: &Link, joints: &mut Vec<Joint>) -> Result<DVec3> {
    let Some(j) = &link.joint else {
        return Ok(DVec3::ZERO);
    };
    ensure!(parent > 0, "root {} cannot carry a hinge", link.name);
    ensure!(
        j.damping >= 0. && j.armature >= 0. && j.axis.is_normalized() && j.pivot.is_finite(),
        "invalid hinge parameters for {}",
        j.name
    );
    joints.push(j.clone());
    Ok(j.pivot)
}

impl Tree {
    pub(crate) fn assemble(assembly: &Assembly) -> Result<Self> {
        let mut frames = BTreeMap::new();
        let mut bodies = Vec::<Body>::new();
        let mut joints = Vec::new();
        for i in ordered(&assembly.links)? {
            let link = &assembly.links[i];
            link.mount.validate().with_context(|| link.name.clone())?;
            let (parent, frame) = match &link.parent {
                Some(name) => frames[name.as_str()],
                None => (0usize, Pose::IDENTITY),
            };
            let mount = frame.then(link.mount);
            let (body, at) = if parent > 0 && link.joint.is_none() {
                (parent, mount)
            } else {
                let pivot = joint_pivot(parent, link, &mut joints)?;
                bodies.push(Body {
                    name: link.name.clone(),
                    parent,
                    mount: mount.then(Pose::translation(pivot)),
                    inertia: [[0.; 6]; 6],
                    visuals: vec![],
                    collisions: vec![],
                    sources: vec![],
                });
                (bodies.len(), Pose::translation(-pivot))
            };
            bodies[body - 1].append(link, at)?;
            frames.insert(link.name.clone(), (body, at));
        }
        let parents: Vec<_> = bodies.iter().map(|l| l.parent).collect();
        let coordinates = coordinates::independent(&parents, &joints)?;
        Ok(Tree {
            bodies,
            joints,
            coordinates,
            frames,
            closures: vec![],
            sensors: Default::default(),
        })
    }

    pub(crate) fn needs_inertia(&self, fixed: bool) -> bool {
        self.bodies
            .iter()
            .skip(usize::from(fixed))
            .any(|b| b.inertia[3][3] <= 0.)
    }

    pub(crate) fn check_mass(&self, report: &mut Report, fixed: bool) {
        for (i, b) in self.bodies.iter().enumerate() {
            if b.inertia[3][3] <= 0. && !(i == 0 && fixed) {
                report.error(
                    "mass.missing",
                    &b.name,
                    "No inertial data for a moving link. System uses prescribed kinematics only.",
                    "Provide mass and inertia or merge it with a rigid parent.",
                );
            }
        }
    }

    pub(crate) fn initial(&self, i: usize) -> Pose {
        let mut frame = self.bodies[i].mount;
        if i > 0 {
            let c = &self.coordinates;
            let angle = c.positions[c.map[i + 5] - 7] * c.scale[i + 5] + c.offset[i - 1];
            frame.rotation *= DQuat::from_axis_angle(self.joints[i - 1].axis, angle);
        }
        frame
    }

    pub(crate) fn collision_pairs(
        &self,
        assembly: &Assembly,
        report: &mut Report,
    ) -> Vec<[usize; 2]> {
        let shapes: Vec<_> = self
            .bodies
            .iter()
            .enumerate()
            .flat_map(|(i, b)| b.collisions.iter().map(move |g| (i, g)))
            .collect();
        let indices: BTreeMap<_, _> = shapes
            .iter()
            .enumerate()
            .map(|(i, (_, g))| (g.part.name.as_str(), i))
            .collect();
        let mut pairs = BTreeSet::new();
        for (a, b) in &assembly.pairs {
            let (Some(&i), Some(&j)) = (indices.get(a.as_str()), indices.get(b.as_str())) else {
                report.warn(
                    "collision.pair",
                    a,
                    format!("Cannot find both shapes of the pair with {b}."),
                    "Check collision names.",
                );
                continue;
            };
            if shapes[i].0 != shapes[j].0 {
                pairs.insert([i.min(j) + 1, i.max(j) + 1]);
            }
        }
        if !assembly.self_collision {
            return pairs.into_iter().collect();
        }
        for (i, &(a, x)) in shapes.iter().enumerate() {
            let candidates = shapes.iter().enumerate().skip(i + 1).filter(|(_, (b, y))| {
                a != *b
                    && self.bodies[*b].parent != a + 1
                    && (x.group & y.mask != 0 || y.group & x.mask != 0)
                    && !self.excluded(assembly, a, *b)
            });
            pairs.extend(candidates.map(|(j, _)| [i + 1, j + 1]));
        }
        pairs.into_iter().collect()
    }
    fn excluded(&self, assembly: &Assembly, a: usize, b: usize) -> bool {
        let (left, right) = (&self.bodies[a].sources, &self.bodies[b].sources);
        assembly.exclusions.iter().any(|(x, y)| {
            left.contains(x) && right.contains(y) || left.contains(y) && right.contains(x)
        })
    }
}
