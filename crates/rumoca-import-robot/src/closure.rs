// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Resolve attachment frames through the same fixed-link and pivot transforms
//! as the inertia. A proven affine loop reuses the ordinary mimic projection.
use crate::{
    assembly::{Closure, Coupling, Joint, Pose},
    coordinates,
    report::Report,
    tree::Tree,
};
use anyhow::{Context, Result, ensure};
use glam::DVec3;

#[derive(Debug)]
pub(crate) struct Bound {
    pub bodies: [usize; 2],
    pub attachments: [Pose; 2],
    pub mask: [bool; 6],
    pub reduced: bool,
}

impl Bound {
    fn bind(tree: &Tree, c: &Closure) -> Result<Self> {
        let endpoint = |i: usize| -> Result<(usize, Pose)> {
            let (id, local) = tree
                .frames
                .get(&c.links[i])
                .with_context(|| format!("unknown closure endpoint {}", c.links[i]))?;
            c.frames[i].validate()?;
            Ok((*id, local.then(c.frames[i])))
        };
        let (a, p) = endpoint(0)?;
        let (b, q) = endpoint(1)?;
        ensure!(a != b, "both endpoints are on the same rigid body");
        Ok(Self {
            bodies: [a, b],
            attachments: [p, q],
            mask: c.constrained,
            reduced: false,
        })
    }
}

fn ancestors(tree: &Tree, mut body: usize) -> Vec<usize> {
    let mut chain = Vec::new();
    while body != 0 {
        chain.push(body);
        body = tree.bodies[body - 1].parent;
    }
    chain
}

fn path(tree: &Tree, [a, b]: [usize; 2]) -> Vec<(usize, f64)> {
    let mut left = ancestors(tree, a);
    let mut right = ancestors(tree, b);
    while !left.is_empty() && left.last() == right.last() {
        left.pop();
        right.pop();
    }
    left.into_iter()
        .map(|i| (i, -1.))
        .chain(right.into_iter().rev().map(|i| (i, 1.)))
        .collect()
}

fn mounts(tree: &Tree) -> Vec<Pose> {
    let mut pose = vec![Pose::IDENTITY];
    for link in &tree.bodies {
        pose.push(pose[link.parent].then(link.mount));
    }
    pose
}

struct Reduction {
    master: usize,
    factors: [(usize, f64); 3],
    closing: f64,
}

// Walk the cut cycle from attachment A to B. For alternating turns (+q,-q,+q)
// about parallel axes, the two moving edge vectors share the same rotation.
// Their sum must vanish in the joint plane. The other two vectors are stationary.
// This certifies coincidence at every q on the reference assembly branch.
fn affine(tree: &Tree, c: &Closure, bound: &Bound) -> Option<Reduction> {
    let axis = c.hinge?;
    let k = axis.abs().max_position();
    let mut mask = [true; 6];
    mask[k + 3] = false;
    if bound.mask != mask || axis.cross(DVec3::AXES[k]).length() > 1e-12 {
        return None;
    }
    let chain = path(tree, bound.bodies);
    let [first, second, third] = chain.as_slice() else {
        return None;
    };
    let pose = mounts(tree);
    let [a, b] = std::array::from_fn(|i| pose[bound.bodies[i]].then(bound.attachments[i]));
    let n = a.rotation * axis;
    let u = pose[second.0].position - pose[first.0].position;
    let v = pose[third.0].position - pose[second.0].position;
    let w = b.position - pose[third.0].position;
    let length = u.length().max(v.length()).max(w.length());
    if a.position.distance(b.position) > 1e-11 * length
        || (a.rotation.inverse() * b.rotation).xyz().length() > 1e-12
        || n.cross(u + w).length() > 1e-11 * length
        || u.cross(v).dot(n).abs() <= 1e-10 * length * length
    {
        return None;
    }
    let mut factors = [(0, 0.); 3];
    for (i, &(child, traversal)) in chain.iter().enumerate() {
        let j = tree.joints.get(child.checked_sub(2)?)?;
        let normal = pose[child].rotation * j.axis;
        if normal.cross(n).length() > 1e-12 || j.coupling.is_some() {
            return None;
        }
        let turn = if i == 1 { -1. } else { 1. };
        factors[i] = (child - 2, turn * traversal * n.dot(normal).signum());
    }
    // Choose the first commanded joint, then prefer the authored home angle.
    let (master, closing) = factors.iter().copied().min_by_key(|&(i, _)| {
        (
            tree.joints[i].controller.is_none(),
            tree.joints[i].position == 0.,
            i,
        )
    })?;
    Some(Reduction {
        master,
        factors,
        closing,
    })
}

fn add_range(j: &mut Joint, closing: f64, [lo, hi]: [f64; 2]) -> Result<()> {
    let (x, y) = (lo * closing, hi * closing);
    let [a, b] = j.range.unwrap_or([f64::NEG_INFINITY, f64::INFINITY]);
    let limit = [a.max(x.min(y)), b.min(x.max(y))];
    ensure!(
        limit[0] < limit[1],
        "empty intersection with closure limits"
    );
    j.range = Some(limit);
    Ok(())
}

fn reduce(tree: &mut Tree, c: &Closure, r: Reduction) -> Result<()> {
    let mut joints = tree.joints.clone();
    let source = joints[r.master].name.clone();
    let home = joints[r.master].position;
    for (i, f) in r.factors {
        if i == r.master {
            continue;
        }
        let scale = f * r.closing;
        ensure!(
            joints[i].position == 0. || (joints[i].position - home * scale).abs() < 1e-10,
            "initial angles disagree on the affine branch"
        );
        joints[i].coupling = Some(Coupling {
            source: source.clone(),
            scale,
            offset: 0.,
        });
    }
    if let Some(limit) = c.range {
        add_range(&mut joints[r.master], r.closing, limit)?;
    }
    let parents = tree.bodies.iter().map(|b| b.parent).collect::<Vec<_>>();
    let coordinates = coordinates::independent(&parents, &joints)?;
    tree.joints = joints;
    tree.coordinates = coordinates;
    Ok(())
}

fn attach(tree: &mut Tree, c: &Closure, report: &mut Report) -> Result<()> {
    let mut bound = Bound::bind(tree, c)?;
    if let Some(r) = affine(tree, c, &bound) {
        reduce(tree, c, r)?;
        bound.reduced = true;
        report.note("closure.affine",&c.name,"Exact affine reduction on the reference assembly branch. Two dependent hinge angles eliminated.");
    } else {
        report.note("closure.nonlinear",&c.name,
            "MultiBodyLie enforces independent bilateral acceleration rows with position and velocity stabilization.");
        if c.range.is_some() {
            report.warn("closure.limit",&c.name,"The cut hinge angle has no independent travel limit.",
                "Check the cut joint's range over the trajectory or move the limited joint into the tree.");
        }
        if c.hinge
            .is_some_and(|axis| axis.cross(DVec3::AXES[axis.abs().max_position()]).length() > 1e-12)
        {
            report.warn(
                "closure.axis",
                &c.name,
                "The mask constrains attachment axes.",
                "Align the closing frame with its hinge axis.",
            );
        }
    }
    tree.closures.push(bound);
    Ok(())
}

pub(crate) fn prepare(tree: &mut Tree, closures: &[Closure], report: &mut Report) {
    for c in closures {
        if let Err(e) = attach(tree, c, report) {
            report.error(
                "closure.invalid",
                &c.name,
                e.to_string(),
                "Check the two link frames, joint limits and home configuration.",
            );
        }
    }
}
