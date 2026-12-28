// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::Model;
use anyhow::{Context, Result, bail, ensure};
use glam::{DMat3, DVec3};
use rumoca_import_robot::{
    assembly::{Assembly, Collision, Controller, Joint, Link, Mass, Part, Pose, Shape},
    orientation,
};
use std::collections::BTreeSet;

fn frame(p: [f64; 3], q: [f64; 4]) -> Result<Pose> {
    Ok(Pose {
        position: p.into(),
        rotation: orientation(q)?,
    })
}

fn slice<T>(values: &[T], i: i32, n: i32) -> Result<&[T]> {
    values
        .get(usize::try_from(i)?..)
        .and_then(|tail| tail.get(..usize::try_from(n).ok()?))
        .context("MJB range outside its table")
}

impl Model<'_> {
    fn labels(&self, kind: &str) -> Result<Vec<String>> {
        let names = self.names(&format!("name_{kind}adr"))?;
        Ok(names
            .iter()
            .enumerate()
            .map(|(i, n)| {
                if n.is_empty() {
                    format!("{kind}_{i}")
                } else {
                    n.to_string()
                }
            })
            .collect())
    }

    /// Build the articulated tree from checked MJB tables. The world is a
    /// separate frame and does not shift the imported link numbering.
    pub fn assembly(&self) -> Result<Assembly> {
        let names = self.labels("body")?;
        let parents = self.ints("body_parentid", 1)?;
        let positions = self.reals::<3>("body_pos")?;
        let rotations = self.reals::<4>("body_quat")?;
        let masses = self.numbers("body_mass")?;
        let moments = self.reals::<3>("body_inertia")?;
        let centers = self.reals::<3>("body_ipos")?;
        let oriented = self.reals::<4>("body_iquat")?;
        let mut robot = Assembly {
            step: Some(self.step),
            gravity: Some(self.gravity),
            self_collision: true,
            fixed_base: true,
            ..Assembly::default()
        };
        for i in 1..names.len() {
            let p = usize::try_from(parents[i])?;
            ensure!(p < i, "invalid parent of body {i}");
            let mut link = Link {
                name: names[i].clone(),
                parent: (p > 0).then(|| names[p].clone()),
                mount: frame(positions[i], rotations[i])?,
                ..Link::default()
            };
            if masses[i] != 0. {
                match Mass::new(
                    masses[i],
                    frame(centers[i], oriented[i])?,
                    DMat3::from_diagonal(moments[i].into()),
                ) {
                    Ok(m) => link.mass = Some(m),
                    Err(e) => robot.report.error(
                        "mjb.mass",
                        &link.name,
                        e.to_string(),
                        "Check the original principal moments.",
                    ),
                }
            }
            robot.links.push(link);
        }
        self.joints(&mut robot)?;
        self.bind_drives(&mut robot)?;
        self.geometry(&mut robot)?;
        self.sensors(&mut robot, &names)?;
        for signature in self.ints("exclude_signature", 1)? {
            let get = |i: i32| names.get(i as usize).cloned().context("invalid exclusion");
            robot
                .exclusions
                .push((get(signature >> 16)?, get(signature & 0xffff)?));
        }
        for id in ["nplugin", "neq", "ntendon", "nflex"] {
            let n = self.size(id)?;
            if n > 0 {
                robot.report.warn(
                    "mjb.extension",
                    id,
                    format!("Unmapped {id} count {n}."),
                    "Supply the corresponding Modelica components.",
                );
            }
        }
        if let Ok(data) = self.training_data("TrainingData") {
            robot.training_data = Some(data);
            robot.report.note("mjb.tables","TrainingData",
                "Included constrained solver tables. The generic Example uses the shared entity solver.");
        }
        Ok(robot)
    }

    fn joints(&self, robot: &mut Assembly) -> Result<()> {
        let kind = self.ints("jnt_type", 1)?;
        let body = self.ints("jnt_bodyid", 1)?;
        let axes = self.reals::<3>("jnt_axis")?;
        let pivots = self.reals::<3>("jnt_pos")?;
        let qa = self.ints("jnt_qposadr", 1)?;
        let va = self.ints("jnt_dofadr", 1)?;
        let names = self.labels("jnt")?;
        let limited = self.flags("jnt_limited")?;
        let limits = self.reals::<2>("jnt_range")?;
        let armature = self.numbers("dof_armature")?;
        let damping = self.numbers("dof_damping")?;
        let q = self.numbers("qpos0")?;
        let keys = if q.is_empty() {
            vec![]
        } else {
            self.keyframes()?
        };
        let home = keys
            .iter()
            .find(|(k, _)| *k == "home")
            .or_else(|| keys.first())
            .map_or(&q, |v| &v.1);
        let mut used = BTreeSet::new();
        for (i, &ty) in kind.iter().enumerate() {
            let b = usize::try_from(body[i])?
                .checked_sub(1)
                .context("joint attached to world")?;
            let link = robot.links.get_mut(b).context("invalid joint body")?;
            if !used.insert(b) {
                robot.report.error(
                    "mjb.multiple",
                    &names[i],
                    "Extra joint is locked.",
                    "Split the body into hinge frames.",
                );
                continue;
            }
            if ty == 0 && link.parent.is_none() {
                let v = slice(home, qa[i], 7)?;
                link.mount = frame(v[..3].try_into()?, v[3..].try_into()?)?;
                robot.fixed_base = false;
            } else if ty == 3 {
                let mut j = Joint::new(names[i].clone(), axes[i].into())?;
                j.pivot = pivots[i].into();
                j.position = *q.get(qa[i] as usize).context("invalid qpos address")?;
                j.remove_reference(&mut link.mount);
                j.position = home[qa[i] as usize];
                j.range = (limited[i] != 0).then_some(limits[i]);
                j.armature = *armature
                    .get(va[i] as usize)
                    .context("invalid dof address")?;
                j.damping = damping[va[i] as usize];
                link.joint = Some(j);
            } else {
                robot.report.error(
                    "mjb.joint",
                    &names[i],
                    format!("Locked joint type {ty}."),
                    "Supply a MultiBodyLie joint for that coordinate.",
                );
            }
        }
        if robot
            .links
            .iter()
            .any(|b| b.parent.is_none() && b.joint.is_some())
        {
            for link in robot.links.iter_mut().filter(|l| l.parent.is_none()) {
                link.parent = Some("world".into())
            }
            robot.links.insert(
                0,
                Link {
                    name: "world".into(),
                    ..Link::default()
                },
            );
        }
        Ok(())
    }

    fn bind_drives(&self, robot: &mut Assembly) -> Result<()> {
        let names = self.labels("jnt")?;
        let target = self.ints("actuator_trnid", 2)?;
        let transmission = self.ints("actuator_trntype", 1)?;
        let dynamics = self.ints("actuator_dyntype", 1)?;
        let gain_kind = self.ints("actuator_gaintype", 1)?;
        let bias_kind = self.ints("actuator_biastype", 1)?;
        let gains = self.reals::<10>("actuator_gainprm")?;
        let bias = self.reals::<10>("actuator_biasprm")?;
        let gear = self.reals::<6>("actuator_gear")?;
        let ctrl_addr = self.ints("actuator_ctrladr", 1)?;
        let controls = self.reals::<2>("actuator_ctrlrange")?;
        let clipped = self.flags("actuator_ctrllimited")?;
        let limited = self.flags("actuator_forcelimited")?;
        let limits = self.reals::<2>("actuator_forcerange")?;
        let joint_limits = self.reals::<2>("jnt_actfrcrange")?;
        let joint_limited = self.flags("jnt_actfrclimited")?;
        for (i, ids) in target.as_chunks::<2>().0.iter().enumerate() {
            let id = ids[0] as usize;
            if transmission[i] != 0
                || dynamics[i] != 0
                || gain_kind[i] != 0
                || !matches!(bias_kind[i], 0 | 1)
                || bias[i][0] != 0.
            {
                robot.report.warn(
                    "mjb.actuator",
                    &format!("actuator {i}"),
                    "Unsupported transmission, gain or bias.",
                    "Add an equivalent Modelica actuator.",
                );
                continue;
            }
            let name = names.get(id).context("invalid transmission target")?;
            let Some(joint) = robot
                .links
                .iter_mut()
                .filter_map(|l| l.joint.as_mut())
                .find(|j| j.name == *name && j.controller.is_none())
            else {
                robot.report.warn(
                    "mjb.drive",
                    name,
                    "No available joint.",
                    "Check multiple drives and locked joints.",
                );
                continue;
            };
            let g = gear[i][0];
            let mut c = Controller::servo(g, gains[i][0], -bias[i][1], -bias[i][2]);
            let a = ctrl_addr[i] as usize;
            if *clipped.get(a).context("invalid control address")? != 0 {
                c.command = controls[a];
            }
            if limited[i] != 0 {
                c.intersect_effort(limits[i], g)?;
            }
            if joint_limited[id] != 0 {
                c.intersect_effort(joint_limits[id], 1.)?;
            }
            if bias[i][1] != 0. {
                c.target = g * joint.position;
            }
            joint.controller = Some(c);
        }
        Ok(())
    }

    fn floats<const N: usize>(&self, name: &str) -> Result<Vec<[f32; N]>> {
        self.data(name, "f32", N)?
            .chunks_exact(4 * N)
            .map(|bytes| {
                let mut row = [0.; N];
                for (out, b) in row.iter_mut().zip(bytes.as_chunks::<4>().0) {
                    *out = f32::from_le_bytes(*b);
                    ensure!(out.is_finite(), "nonfinite value in {name}");
                }
                Ok(row)
            })
            .collect()
    }

    fn mesh(&self, id: usize) -> Result<Shape> {
        let range = |name: &str| {
            self.ints(name, 1)?
                .get(id)
                .copied()
                .context("invalid mesh id")
        };
        let vertices = slice(
            &self.floats::<3>("mesh_vert")?,
            range("mesh_vertadr")?,
            range("mesh_vertnum")?,
        )?
        .to_vec();
        let from = range("mesh_faceadr")?
            .checked_mul(3)
            .context("face offset")?;
        let count = range("mesh_facenum")?
            .checked_mul(3)
            .context("face count")?;
        let indices = slice(&self.ints("mesh_face", 3)?, from, count)?
            .iter()
            .map(|&i| i as u32)
            .collect();
        Ok(Shape::Triangles { vertices, indices })
    }

    fn shape(&self, kind: i32, d: [f64; 3], id: i32) -> Result<Shape> {
        Ok(match kind {
            2 => Shape::Sphere(d[0]),
            3 => Shape::Capsule {
                radius: d[0],
                length: 2. * d[1],
            },
            4 => Shape::Ellipsoid(d.into()),
            5 => Shape::Cylinder {
                radius: d[0],
                length: 2. * d[1],
            },
            6 => Shape::Box(2. * DVec3::from(d)),
            7 => self.mesh(usize::try_from(id)?)?,
            _ => bail!("unsupported MJB shape {kind}"),
        })
    }

    fn geometry(&self, robot: &mut Assembly) -> Result<()> {
        let names = self.labels("geom")?;
        let body = self.ints("geom_bodyid", 1)?;
        let kind = self.ints("geom_type", 1)?;
        let sizes = self.reals::<3>("geom_size")?;
        let pos = self.reals::<3>("geom_pos")?;
        let rot = self.reals::<4>("geom_quat")?;
        let rgba = self.floats::<4>("geom_rgba")?;
        let data = self.ints("geom_dataid", 1)?;
        let filter = self.ints("geom_contype", 1)?;
        let accepts = self.ints("geom_conaffinity", 1)?;
        let layer = self.ints("geom_group", 1)?;
        let mut paired = BTreeSet::new();
        let ids = self.ints("pair_geom1", 1)?;
        for (a, b) in ids.into_iter().zip(self.ints("pair_geom2", 1)?) {
            let (a, b) = (a as usize, b as usize);
            ensure!(a < names.len() && b < names.len(), "invalid pair indices");
            paired.extend([a, b]);
            if body[a] > 0 && body[b] > 0 {
                robot.pairs.push((names[a].clone(), names[b].clone()));
            }
        }
        let offset = robot.links.len() + 1 - self.size("nbody")?;
        for i in 0..names.len() {
            if body[i] == 0 && kind[i] != 0 {
                robot.report.warn(
                    "mjb.world",
                    &names[i],
                    "Skipped a fixed world object.",
                    "Add it to the scene.",
                );
            }
            if body[i] == 0 {
                continue;
            }
            let link = robot
                .links
                .get_mut(usize::try_from(body[i])? + offset - 1)
                .context("bad shape body")?;
            let shape = match self.shape(kind[i], sizes[i], data[i]) {
                Ok(shape) => shape,
                Err(e) => {
                    robot.report.error(
                        "mjb.geometry",
                        &names[i],
                        e.to_string(),
                        "Check mesh data or provide a replacement.",
                    );
                    continue;
                }
            };
            let part = Part {
                name: names[i].clone(),
                pose: frame(pos[i], rot[i])?,
                shape,
                color: Some(rgba[i].map(f64::from)),
            };
            if layer[i] <= 2 && rgba[i][3] > 0. {
                link.visuals.push(part.clone());
            }
            if filter[i] != 0 || accepts[i] != 0 || paired.contains(&i) {
                link.collisions.push(Collision {
                    part,
                    group: filter[i] as u32,
                    mask: accepts[i] as u32,
                });
            }
        }
        Ok(())
    }
}
