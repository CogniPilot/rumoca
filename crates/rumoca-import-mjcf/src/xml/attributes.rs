// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use anyhow::{Context, Result, bail, ensure};
use glam::{DMat3, DQuat, DVec3};
use roxmltree::Node;
use rumoca_import_robot::{
    assembly::Pose,
    numbers::{parse, scalar, vector},
    orientation,
};
use std::collections::BTreeMap;

#[derive(Default, Clone)]
pub(super) struct Fields(BTreeMap<String, String>);

impl Fields {
    pub(super) fn get(&self, key: &str) -> Option<&str> {
        self.0.get(key).map(String::as_str)
    }
    pub(super) fn at(&self, key: &str) -> Result<&str> {
        self.get(key).with_context(|| format!("missing {key}"))
    }
    pub(super) fn number(&self, key: &str, default: f64) -> Result<f64> {
        scalar(self.get(key), default)
    }
    pub(super) fn array<const N: usize>(&self, key: &str, default: [f64; N]) -> Result<[f64; N]> {
        vector(self.get(key), default)
    }
    pub(super) fn xyz(&self, key: &str) -> Result<DVec3> {
        Ok(self.array(key, [0.; 3])?.into())
    }
    pub(super) fn integer(&self, key: &str, default: u32) -> Result<u32> {
        match self.get(key) {
            Some(s) => Ok(s.parse::<i32>()? as u32),
            None => Ok(default),
        }
    }
    pub(super) fn range(&self, prefix: &str) -> Result<Option<[f64; 2]>> {
        let mode = self.get(&format!("{prefix}limited")).unwrap_or("auto");
        if mode == "false" {
            return Ok(None);
        }
        match self.get(&format!("{prefix}range")) {
            Some(v) => {
                let [lo, hi] = parse(v)?;
                ensure!(lo < hi, "invalid {prefix}range");
                Ok(Some([lo, hi]))
            }
            None if mode == "true" => bail!("missing {prefix}range"),
            _ => Ok(None),
        }
    }
    fn overlay(&mut self, node: Node<'_, '_>) {
        const ROT: [&str; 5] = ["quat", "axisangle", "euler", "xyaxes", "zaxis"];
        if ROT.iter().any(|&key| node.has_attribute(key)) {
            for k in ROT {
                self.0.remove(k);
            }
        }
        self.0.extend(
            node.attributes()
                .map(|a| (a.name().into(), a.value().into())),
        );
    }
}

type Class = BTreeMap<String, Fields>;
pub(super) struct Defaults {
    classes: BTreeMap<String, Class>,
    pub angle: f64,
    pub mesh_dir: String,
    sequence: String,
}

impl Defaults {
    pub(super) fn load(root: Node<'_, '_>) -> Result<Self> {
        let mut compiler = Fields::default();
        for node in root.children().filter(|n| n.has_tag_name("compiler")) {
            compiler.overlay(node);
        }
        let angle = match compiler.get("angle").unwrap_or("degree") {
            "radian" => 1.,
            "degree" => std::f64::consts::PI / 180.,
            other => bail!("unknown MJCF angle unit {other}"),
        };
        let mut result = Self {
            classes: BTreeMap::from([("main".into(), Class::default())]),
            angle,
            mesh_dir: compiler
                .get("meshdir")
                .or_else(|| compiler.get("assetdir"))
                .unwrap_or_default()
                .into(),
            sequence: compiler.get("eulerseq").unwrap_or("xyz").into(),
        };
        for node in root.children().filter(|n| n.has_tag_name("default")) {
            result.add(node, result.classes["main"].clone());
        }
        Ok(result)
    }
    fn add(&mut self, node: Node<'_, '_>, mut class: Class) {
        let entries = node.children().filter(Node::is_element);
        for field in entries.clone().filter(|n| !n.has_tag_name("default")) {
            class
                .entry(field.tag_name().name().into())
                .or_default()
                .overlay(field);
        }
        for child in entries.filter(|n| n.has_tag_name("default")) {
            self.add(child, class.clone());
        }
        self.classes
            .insert(node.attribute("class").unwrap_or("main").into(), class);
    }
    pub(super) fn fields(&self, node: Node<'_, '_>) -> Result<Fields> {
        let key = node
            .attribute("class")
            .or_else(|| {
                node.ancestors()
                    .skip(1)
                    .find_map(|p| p.attribute("childclass"))
            })
            .unwrap_or("main");
        let class = self
            .classes
            .get(key)
            .with_context(|| format!("missing MJCF default class {key}"))?;
        let mut attr = class
            .get(node.tag_name().name())
            .cloned()
            .unwrap_or_default();
        attr.overlay(node);
        Ok(attr)
    }

    fn rotation(&self, attrs: &Fields) -> Result<DQuat> {
        if let Some(v) = attrs.get("axisangle") {
            let [x, y, z, angle] = parse(v)?;
            let axis = DVec3::new(x, y, z)
                .try_normalize()
                .context("invalid rotation axis")?;
            return Ok(DQuat::from_axis_angle(axis, angle * self.angle));
        }
        if let Some(v) = attrs.get("euler") {
            let a = parse::<3>(v)?;
            ensure!(self.sequence.len() == 3, "expected three Euler angles");
            let mut q = DQuat::IDENTITY;
            for (axis, angle) in self.sequence.chars().zip(a) {
                let rot = match axis.to_ascii_lowercase() {
                    'x' => DQuat::from_rotation_x(angle * self.angle),
                    'y' => DQuat::from_rotation_y(angle * self.angle),
                    'z' => DQuat::from_rotation_z(angle * self.angle),
                    _ => bail!("invalid Euler sequence"),
                };
                q = compose_euler(q, rot, axis);
            }
            return Ok(q.normalize());
        }
        if let Some(v) = attrs.get("xyaxes") {
            let [a, b, c, d, e, f] = parse(v)?;
            let x = DVec3::new(a, b, c)
                .try_normalize()
                .context("invalid x axis")?;
            let z = x
                .cross(DVec3::new(d, e, f))
                .try_normalize()
                .context("parallel axes")?;
            return Ok(DQuat::from_mat3(&DMat3::from_cols(x, z.cross(x), z)).normalize());
        }
        if attrs.get("zaxis").is_some() {
            let z = attrs
                .xyz("zaxis")?
                .try_normalize()
                .context("invalid z axis")?;
            return Ok(DQuat::from_rotation_arc(DVec3::Z, z));
        }
        orientation(attrs.array("quat", [1., 0., 0., 0.])?)
    }

    pub(super) fn pose(&self, a: &Fields) -> Result<Pose> {
        Ok(Pose {
            position: a.xyz("pos")?,
            rotation: self.rotation(a)?,
        })
    }
}

fn compose_euler(q: DQuat, rot: DQuat, axis: char) -> DQuat {
    if axis.is_ascii_lowercase() {
        q * rot
    } else {
        rot * q
    }
}
