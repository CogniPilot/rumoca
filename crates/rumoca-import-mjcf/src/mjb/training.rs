// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Optional lossless training-table export for a floating PD hinge tree.
//! Validate the receiving contract separately from decoding the wire format.
use super::Model;
use anyhow::{Context, Result, ensure};
use glam::{DMat3, DVec3};
use rumoca_import_robot::{literal::constant, spatial_inertia};
use std::{collections::BTreeSet, fmt::Write};

// MJB stores normalized scalar-first rotations. Preserve the original
// components and form the quadratic rotation, including its diagonal.
fn rotation([w, x, y, z]: [f64; 4]) -> Result<DMat3> {
    let (ww, xx, yy, zz) = (w * w, x * x, y * y, z * z);
    ensure!(
        (ww + xx + yy + zz - 1.).abs() < 1e-9,
        "non-unit MJB quaternion"
    );
    Ok(DMat3::from_cols_array_2d(&[
        [
            ww + xx - yy - zz,
            2. * (x * y + w * z),
            2. * (x * z - w * y),
        ],
        [
            2. * (x * y - w * z),
            ww - xx + yy - zz,
            2. * (y * z + w * x),
        ],
        [
            2. * (x * z + w * y),
            2. * (y * z - w * x),
            ww - xx - yy + zz,
        ],
    ]))
}

impl Model<'_> {
    /// Recreate the table interface used by the constrained MultiBodyLie models.
    /// A different solver, implicit collision filters, or non-PD actuator cannot
    /// silently become a training reference.
    pub fn training_data(&self, package: &str) -> Result<String> {
        ensure!(
            rumoca_core::is_plain_class_path(package),
            "invalid package path"
        );
        let (within, name) = rumoca_core::split_last_top_level(package)
            .map_or((String::new(), package), |(ns, n)| (format!(" {ns}"), n));
        let mut s = format!("within{within};\npackage {name}\n");
        self.check_tree()?;
        ensure!(
            self.integrator == 3 && self.solver == 2 && self.cone == 0,
            "expected implicitfast, Newton and a pyramidal cone"
        );
        ensure!(
            self.features == [0; 3] && self.disable_flags & !(1 << 15) == 0,
            "incompatible solver flags"
        );
        for item in ["nplugin", "neq", "nflex", "ntendon", "na"] {
            ensure!(self.size(item)? == 0, "unsupported training feature {item}");
        }
        constant(&mut s, "stepSize", &self.step)?;
        constant(&mut s, "gravity", &self.gravity)?;
        let keys = self.keyframes()?;
        let home = keys
            .iter()
            .find(|(key, _)| *key == "home")
            .or_else(|| keys.first());
        let default = self.numbers("qpos0")?;
        constant(&mut s, "home", home.map_or(&default, |(_, v)| v))?;
        if let Some((_, v)) = keys.iter().find(|(key, _)| *key == "knees_bent") {
            constant(&mut s, "kneesBent", v)?;
        }
        self.bodies(&mut s)?;
        self.drives(&mut s)?;
        self.contacts(&mut s)?;
        constant(&mut s, "meanInertia", &self.mean_inertia)?;
        let weights = self
            .reals::<2>("body_invweight0")?
            .into_iter()
            .skip(1)
            .map(|v| v[0])
            .collect::<Vec<_>>();
        constant(&mut s, "bodyInvWeight", &weights)?;
        constant(
            &mut s,
            "hingeInvWeight",
            &self.numbers("dof_invweight0")?[6..],
        )?;
        writeln!(s, "end {name};")?;
        Ok(s)
    }

    pub(super) fn check_tree(&self) -> Result<()> {
        let b = self.size("nbody")?;
        ensure!(
            b >= 3
                && self.size("njnt")? == b - 1
                && self.size("nv")? == b + 4
                && self.size("nq")? == b + 5,
            "expected one free root and one hinge on each descendant"
        );
        let parents = self.ints("body_parentid", 1)?;
        let types = self.ints("jnt_type", 1)?;
        let offsets = self.reals::<3>("jnt_pos")?;
        let bodies = self.ints("jnt_bodyid", 1)?;
        let positions = self.ints("jnt_qposadr", 1)?;
        let velocities = self.ints("jnt_dofadr", 1)?;
        for i in 0..types.len() {
            let parent = parents[i + 1];
            let root = i == 0;
            ensure!(
                bodies[i] == (i + 1) as i32
                    && types[i] == if root { 0 } else { 3 }
                    && (if root {
                        parent == 0
                    } else {
                        parent > 0 && parent <= i as i32
                    }),
                "expected parent-first floating tree at joint {i}"
            );
            ensure!(
                root || offsets[i] == [0.; 3],
                "off-center hinge {i} needs a frame transform"
            );
            ensure!(
                positions[i] == if root { 0 } else { (i + 6) as i32 }
                    && velocities[i] == if root { 0 } else { (i + 5) as i32 },
                "misaligned joint {i}"
            );
        }
        ensure!(
            self.numbers("qpos0")?[7..].iter().all(|&x| x == 0.),
            "nonzero hinge reference"
        );
        Ok(())
    }

    fn bodies(&self, s: &mut String) -> Result<()> {
        let mass = self.numbers("body_mass")?;
        let center = self.reals::<3>("body_ipos")?;
        let principal = self.reals::<3>("body_inertia")?;
        let rotations = self.reals::<4>("body_iquat")?;
        let tensors = (1..mass.len())
            .map(|i| {
                let r = rotation(rotations[i])?;
                spatial_inertia(
                    mass[i],
                    center[i].into(),
                    r * DMat3::from_diagonal(principal[i].into()) * r.transpose(),
                )
            })
            .collect::<Result<Vec<_>>>()?;
        let mounts = self.reals::<4>("body_quat")?;
        let matrices = mounts[2..]
            .iter()
            .map(|q| Ok(rotation(*q)?.transpose().to_cols_array_2d()))
            .collect::<Result<Vec<_>>>()?;
        constant(s, "parent", &self.ints("body_parentid", 1)?[1..])?;
        constant(s, "offset", &self.reals::<3>("body_pos")?[2..])?;
        constant(s, "mount", &matrices)?;
        constant(s, "axis", &self.reals::<3>("jnt_axis")?[1..])?;
        constant(s, "bodyMass", &mass[1..])?;
        constant(s, "center", &center[1..])?;
        constant(s, "principal", &principal[1..])?;
        constant(s, "inertiaOrientation", &rotations[1..])?;
        constant(s, "inertia", &tensors)?;
        constant(s, "armature", &self.numbers("dof_armature")?[6..])?;
        constant(s, "damping", &self.numbers("dof_damping")?[6..])?;
        constant(s, "frictionLoss", &self.numbers("dof_frictionloss")?[6..])?;
        constant(s, "jointRange", &self.reals::<2>("jnt_range")?[1..])?;
        Ok(())
    }

    fn drives(&self, s: &mut String) -> Result<()> {
        let n = self.size("njnt")? - 1;
        for dim in ["nu", "nactuator", "nout"] {
            ensure!(
                self.size(dim)? == n,
                "expected a single position servo per joint ({dim})"
            );
        }
        for (field, want) in [
            ("actuator_trntype", 0),
            ("actuator_dyntype", 0),
            ("actuator_gaintype", 0),
            ("actuator_biastype", 1),
        ] {
            ensure!(
                self.ints(field, 1)?.iter().all(|&x| x == want),
                "unsupported {field}"
            );
        }
        ensure!(
            self.ints("actuator_trnid", 2)?
                .as_chunks::<2>()
                .0
                .iter()
                .enumerate()
                .all(|(i, r)| r[0] == (i + 1) as i32)
                && self.reals::<6>("actuator_gear")?.iter().all(|g| g[0] == 1.),
            "expected unit gear in hinge order"
        );
        let kp: Vec<_> = self
            .reals::<10>("actuator_gainprm")?
            .iter()
            .map(|p| p[0])
            .collect();
        let bias = self.reals::<10>("actuator_biasprm")?;
        ensure!(
            kp.iter()
                .zip(&bias)
                .all(|(&k, b)| b[0] == 0. && b[1] == -k && k > 0. && b[2] <= 0.),
            "expected PD position servos"
        );
        let kd: Vec<_> = bias.iter().map(|b| -b[2]).collect();
        let limits = self.reals::<2>("jnt_actfrcrange")?;
        ensure!(
            self.flags("jnt_actfrclimited")?[1..]
                .iter()
                .all(|&v| v == 1)
                && limits[1..].iter().all(|[l, h]| *h > 0. && *l == -*h)
                && self.flags("actuator_forcelimited")?.iter().all(|&v| v == 0)
                && self.flags("actuator_ctrllimited")?.iter().all(|&v| v == 1),
            "expected symmetric joint effort limits and clipped controls"
        );
        let effort: Vec<_> = limits[1..].iter().map(|r| r[1]).collect();
        constant(s, "kp", &kp)?;
        constant(s, "kd", &kd)?;
        constant(s, "effortLimit", &effort)?;
        constant(s, "controlRange", &self.reals::<2>("actuator_ctrlrange")?)?;
        constant(s, "mountOrientation", &self.reals::<4>("body_quat")?[2..])?;
        Ok(())
    }

    fn contacts(&self, s: &mut String) -> Result<()> {
        let kind = self.ints("geom_type", 1)?;
        let body = self.ints("geom_bodyid", 1)?;
        let center = self.reals::<3>("geom_pos")?;
        let rot = self.reals::<4>("geom_quat")?;
        let size = self.reals::<3>("geom_size")?;
        let count = self.size("nbody")? as i32;
        ensure!(
            kind.first() == Some(&0)
                && body[0] == 0
                && center[0][2] == 0.
                && rot[0] == [1., 0., 0., 0.],
            "expected a horizontal floor at geometry 0"
        );
        ensure!(
            self.ints("geom_contype", 1)?[1..].iter().all(|&v| v == 0)
                && self.ints("geom_conaffinity", 1)?[1..]
                    .iter()
                    .all(|&v| v == 0),
            "expected explicit collision pairs"
        );
        let (mut a, mut b, mut half, mut radius) = (vec![], vec![], vec![], vec![]);
        for i in 1..kind.len() {
            ensure!(
                (1..count).contains(&body[i]) && matches!(kind[i], 2 | 3),
                "unsupported collision shape {i}"
            );
            let length = if kind[i] == 2 { 0. } else { size[i][1] };
            ensure!(
                length >= 0. && size[i][0] > 0.,
                "invalid radius or half-length at shape {i}"
            );
            let d = rotation(rot[i])?.z_axis * length;
            a.push((DVec3::from_array(center[i]) + d).to_array());
            b.push((DVec3::from_array(center[i]) - d).to_array());
            half.push(length);
            radius.push(size[i][0]);
        }
        constant(s, "geomCenter", &center[1..])?;
        constant(s, "geomOrientation", &rot[1..])?;
        constant(s, "geomHalfLength", &half)?;
        constant(s, "body", &body[1..])?;
        constant(s, "endpointA", &a)?;
        constant(s, "endpointB", &b)?;
        constant(s, "radius", &radius)?;
        let pairs: Vec<_> = self
            .ints("pair_geom1", 1)?
            .into_iter()
            .zip(self.ints("pair_geom2", 1)?)
            .map(|(a, b)| [a, b])
            .collect();
        let width = contact_width(&self.ints("body_parentid", 1)?, &body, &pairs)?;
        constant(s, "maxContactColumns", &width)?;
        constant(s, "pair", &pairs)?;
        let dim = self.ints("pair_dim", 1)?;
        ensure!(
            dim.iter().all(|d| matches!(d, 1 | 3)),
            "unsupported contact dimension"
        );
        constant(s, "contactDimension", &dim)?;
        let fr = self.reals::<5>("pair_friction")?;
        ensure!(
            fr.iter().all(|p| p[0] == p[1]),
            "anisotropic contact friction"
        );
        constant(
            s,
            "slidingFriction",
            &fr.iter().map(|p| p[0]).collect::<Vec<_>>(),
        )?;
        self.coefficients::<2>(s, "solref")?;
        self.coefficients::<5>(s, "solimp")
    }

    fn coefficients<const N: usize>(&self, s: &mut String, name: &str) -> Result<()> {
        let v = self.reals::<N>(&format!("pair_{name}"))?;
        let j = self.reals::<N>(&format!("jnt_{name}"))?;
        let common = v.first().context("missing contact parameters")?;
        ensure!(
            v.iter().chain(&j[1..]).all(|x| x == common),
            "training tables require uniform {name}"
        );
        constant(s, name, common)
    }
}

// A floating root supplies six DOFs when it lies on only one contact path.
fn contact_width(parents: &[i32], body: &[i32], pairs: &[[i32; 2]]) -> Result<usize> {
    let mut paths = vec![BTreeSet::new()];
    for (i, &parent) in parents.iter().enumerate().skip(1) {
        let mut path = paths[parent as usize].clone();
        path.insert(i);
        paths.push(path);
    }
    let mut max = 0;
    for &[a, b] in pairs {
        let get = |g: i32| -> Result<_> {
            let id = *body
                .get(usize::try_from(g)?)
                .context("unknown contact geometry")?;
            paths
                .get(usize::try_from(id)?)
                .context("unknown contact body")
        };
        let width = get(a)?
            .symmetric_difference(get(b)?)
            .map(|&i| if i == 1 { 6 } else { 1 })
            .sum();
        max = max.max(width);
    }
    Ok(max)
}
