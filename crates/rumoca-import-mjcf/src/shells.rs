// SPDX-License-Identifier: Apache-2.0
//! Select an explicit collision primitive on each named link in a profile.
use super::{Tree, attr, numbers, rotation, xyz};
use anyhow::{Context, Result, ensure};
use glam::DMat3;
use roxmltree::Node;
use serde::Deserialize;
use serde_json::json;
use std::collections::BTreeSet;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Selection {
    class: String,
    boxes: Vec<String>,
    rounded_cylinders: Vec<String>,
}

impl Selection {
    pub(super) fn bind(&self, tree: &mut Tree) -> Result<()> {
        let mut seen = BTreeSet::new();
        let mut links = Vec::new();
        let mut boxes = Vec::new();
        let mut positions = Vec::new();
        let mut frames = Vec::new();
        let mut sizes = Vec::new();
        for (names, kind) in [(&self.boxes, "box"), (&self.rounded_cylinders, "cylinder")] {
            for name in names {
                ensure!(seen.insert(name), "duplicate shell owner {name}");
                let (index, geom) = self.primitive(tree, name, kind)?;
                ensure!(!geom.has_attribute("fromto"), "expand fromto on {name}");
                let size = numbers(attr(geom, "size")?)?;
                let columns = DMat3::from_quat(rotation(geom)?).to_cols_array_2d();
                let is_box = kind == "box";
                sizes.push(dimensions(is_box, &size).with_context(|| name.clone())?);
                positions.push(xyz(geom)?);
                frames.push(shell_frame(is_box, columns));
                boxes.push(is_box);
                links.push(index);
            }
        }
        ensure!(!links.is_empty(), "select at least one shell owner");
        tree.data["shellCount"] = json!(links.len());
        tree.data["shellBody"] = json!(links);
        tree.data["shellBox"] = json!(boxes);
        tree.data["shellR"] = json!(positions);
        tree.data["shellT"] = json!(frames);
        tree.data["shellSize"] = json!(sizes);
        Ok(())
    }

    fn primitive<'a>(
        &self,
        tree: &Tree<'a>,
        name: &str,
        kind: &str,
    ) -> Result<(usize, Node<'a, 'a>)> {
        let (index, body) = tree
            .bodies
            .iter()
            .enumerate()
            .find(|(_, body)| body.attribute("name") == Some(name))
            .with_context(|| format!("unknown shell owner {name}"))?;
        let mut matching = body.children().filter(|n| {
            n.has_tag_name("geom")
                && n.attribute("class") == Some(self.class.as_str())
                && n.attribute("type") == Some(kind)
        });
        let geom = matching
            .next()
            .with_context(|| format!("missing {kind} shell on {name}"))?;
        ensure!(
            matching.next().is_none(),
            "ambiguous {kind} shell on {name}"
        );
        Ok((index + 1, geom))
    }
}

/// Rows map owner to shape. MJCF uses local Z, ECS capsules use local X.
fn shell_frame(is_box: bool, [x, y, z]: [[f64; 3]; 3]) -> [[f64; 3]; 3] {
    if is_box { [x, y, z] } else { [z, x, y] }
}

fn dimensions(is_box: bool, size: &[f64]) -> Result<[f64; 3]> {
    ensure!(
        size.iter().all(|&s| s > 0.0),
        "expected positive shell dimensions"
    );
    if is_box {
        return size.try_into().context("expected three box half extents");
    }
    let &[radius, half] = size else {
        anyhow::bail!("expected cylinder radius and half length");
    };
    ensure!(
        half >= radius,
        "cylinder too short for an inscribed capsule"
    );
    Ok([radius, half - radius, 0.0])
}
