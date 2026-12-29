// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Morphology retargeting before the Modelica quaternion and velocity resampler.
//! The two hand targets are on opposite faces of the oriented, unscaled payload.
use super::{PARENT, Plant};
use anyhow::{Context, Result, ensure};
use glam::{DQuat, DVec3 as V};
use nalgebra::{DMatrix, DVector};
use rumoca_import_robot::assembly::Pose;
use std::{fs, path::Path};

const SCALE: f64 = 1.305;
// The reference touches the cardboard long before the load leaves the ground.
// Close both hands at the end of the crouch, just before the lift.
const CONTACT: usize = 202;
const PALM: [(usize, usize); 2] = [(22, 28), (29, 32)];

fn pose(row: &[f64]) -> Pose {
    Pose {
        position: V::from_slice(&row[4..7]),
        rotation: DQuat::from_xyzw(row[1], row[2], row[3], row[0]).normalize(),
    }
}

fn ground(plant: &Plant, frame: &[Pose; 30]) -> f64 {
    [(6, 5), (12, 16)]
        .into_iter()
        .flat_map(|(owner, start)| {
            plant.capsules[start..start + 7].iter().map(move |c| {
                frame[owner]
                    .transform(c.a)
                    .z
                    .min(frame[owner].transform(c.b).z)
                    - c.radius
            })
        })
        .fold(f64::INFINITY, f64::min)
}

fn targets(payload: Pose) -> [(V, V); 2] {
    let r = payload.rotation * DQuat::from_xyzw(0.51766, 0.85052, -0.02134, 0.09049).normalize();
    let center = payload.transform(V::new(0.00055, -0.00205, 0.0086));
    [-1., 1.].map(|side| {
        let normal = r * V::X * side;
        (
            center + normal * (0.16887 + 0.037 - 0.001) - V::Z * 0.025,
            normal,
        )
    })
}

// Damped least squares in the independently driven arm and torso coordinates.
// A second residual keeps the capsule axis tangent to the box face.
fn grasp(plant: &Plant, root: Pose, payload: Pose, q: &mut [f64]) -> Result<f64> {
    let reference = q.to_vec();
    let goals = targets(payload);
    let mut error = 0.;
    for _ in 0..24 {
        let frame = plant.forward(root, q);
        let mut jac = DMatrix::zeros(8, 17);
        let mut residual = DVector::zeros(8);
        error = 0.;
        for (i, (link, shape)) in PALM.into_iter().enumerate() {
            let c = &plant.capsules[shape];
            let p = frame[link].transform(0.5 * (c.a + c.b));
            let tangent = frame[link].rotation * (c.b - c.a) * 0.5;
            let (goal, n) = goals[i];
            let delta = goal - p;
            error = f64::max(error, delta.length());
            for a in 0..3 {
                residual[i * 4 + a] = delta[a];
            }
            residual[i * 4 + 3] = -tangent.dot(n);
            let mut body = link;
            while body >= 13 {
                let axis = frame[body].rotation * plant.hinges[body - 1].axis;
                let dp = axis.cross(p - frame[body].position);
                for a in 0..3 {
                    jac[(i * 4 + a, body - 13)] = dp[a];
                }
                jac[(i * 4 + 3, body - 13)] = axis.cross(tangent).dot(n);
                body = PARENT[body];
            }
        }
        let mut h = jac.transpose() * &jac;
        let mut rhs = jac.transpose() * residual;
        for i in 0..17 {
            let weight = if i < 3 { 0.0012 } else { 0.00007 };
            h[(i, i)] += 0.0004 + weight;
            rhs[i] += weight * (reference[12 + i] - q[12 + i]);
        }
        let step = h.cholesky().context("singular arm task")?.solve(&rhs);
        for i in 0..17 {
            let [lo, hi] = plant.hinges[i + 12].range;
            q[i + 12] = (q[i + 12] + step[i].clamp(-0.14, 0.14)).clamp(lo + 0.01, hi - 0.01);
        }
    }
    Ok(error)
}

fn retarget_frame(plant: &Plant, i: usize, row: &mut [f64; 43]) -> Result<f64> {
    let mut root = pose(row);
    let mut load = pose(&row[36..]);
    root.position *= SCALE;
    load.position = V::Z * 0.18 + (load.position - V::Z * 0.18) * SCALE;
    let mut q = [0.; 29];
    for (j, h) in plant.hinges.iter().enumerate() {
        let [lo, hi] = h.range;
        q[j] = row[7 + j].clamp(lo + 0.01, hi - 0.01);
    }
    let bend = ((i as f64 - 154.) / 23.).clamp(0., 1.) * ((222. - i as f64) / 24.).clamp(0., 1.);
    let bend = bend * bend * (3. - 2. * bend) * 0.42;
    for hip in [0, 6] {
        q[hip] -= bend * 0.52;
        q[hip + 3] += bend;
        q[hip + 4] -= bend * 0.48;
    }
    root.position.z -= ground(plant, &plant.forward(root, &q));
    row[4..7].copy_from_slice(&root.position.to_array());
    row[40..43].copy_from_slice(&load.position.to_array());
    let nominal = q;
    let ramp = ((i as f64 - CONTACT as f64 + 32.) / 32.).clamp(0., 1.);
    let error = if ramp > 0. {
        grasp(plant, root, load, &mut q)?
    } else {
        0.
    };
    for k in 0..29 {
        row[7 + k] = nominal[k] + (q[k] - nominal[k]) * ramp * ramp * (3. - 2. * ramp);
    }
    Ok(if i >= CONTACT { error } else { 0. })
}

pub(super) fn retarget(plant: &Plant, input: &Path, out: &Path) -> Result<()> {
    let bytes = fs::read(input)?;
    ensure!(bytes.len() == 395 * 43 * 8, "expected 395 source poses");
    let mut result = Vec::with_capacity(bytes.len());
    let mut worst = 0.;
    let mut total = 0.;
    for (i, src) in bytes.chunks_exact(43 * 8).enumerate() {
        let mut q = [0.; 43];
        for (x, b) in q.iter_mut().zip(src.as_chunks::<8>().0) {
            *x = f64::from_le_bytes(*b);
        }
        let error = retarget_frame(plant, i, &mut q)?;
        ensure!(q.iter().all(|x| x.is_finite()), "bad pose {i}");
        worst = f64::max(worst, error);
        total += error;
        result.extend(q.into_iter().flat_map(f64::to_le_bytes));
    }
    println!(
        "A3 bilateral palm-center target error (worse hand): mean {:.2} mm, peak {:.2} mm",
        1000. * total / (395 - CONTACT) as f64,
        1000. * worst
    );
    ensure!(
        worst < 0.012,
        "A3 reference palm is outside grasp tolerance"
    );
    fs::write(out, result)?;
    Ok(())
}
