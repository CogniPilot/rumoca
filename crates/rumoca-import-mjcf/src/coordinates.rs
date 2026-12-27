// SPDX-License-Identifier: Apache-2.0
use super::*;
use std::collections::BTreeSet;

#[derive(Clone, Copy)]
struct Coord {
    index: usize,
    scale: f64,
    offset: f64,
}

fn mapping(root: Node, joints: &[Node]) -> Result<Vec<Coord>> {
    let names = joints
        .iter()
        .map(|j| attr(*j, "name"))
        .collect::<Result<Vec<_>>>()?;
    let mut links = BTreeMap::new();
    for entry in root
        .children()
        .filter(|n| n.has_tag_name("equality"))
        .flat_map(|n| n.children().filter(Node::is_element))
    {
        ensure!(
            entry.has_tag_name("joint") && entry.attribute("active").unwrap_or("true") == "true",
            "expected active joint coupling"
        );
        let dep = attr(entry, "joint1")?;
        let src = attr(entry, "joint2")?;
        let [offset, scale, a, b, c] = vector(entry, "polycoef", [0., 1., 0., 0., 0.])?;
        ensure!(
            names.contains(&dep)
                && names.contains(&src)
                && [a, b, c] == [0.; 3]
                && links.insert(dep, (src, scale, offset)).is_none(),
            "invalid affine coupling for {dep}"
        );
    }
    let mut ids = BTreeMap::new();
    for name in &names {
        if !links.contains_key(name) {
            ids.insert(*name, ids.len() + 7);
        }
    }
    names
        .into_iter()
        .map(|mut name| {
            let (mut scale, mut offset) = (1., 0.);
            let mut seen = BTreeSet::new();
            while let Some(&(src, m, b)) = links.get(name) {
                ensure!(seen.insert(name), "cyclic coupling for {name}");
                offset += scale * b;
                scale *= m;
                name = src;
            }
            Ok(Coord {
                index: ids[name],
                scale,
                offset,
            })
        })
        .collect()
}

fn projection(parents: &[usize], map: &[usize], size: usize) -> Result<Value> {
    let rumoca_import_robot::coordinates::Packed {
        targets,
        columns,
        starts,
        multiplicity,
    } = rumoca_import_robot::coordinates::projection(parents, map, size)?;
    Ok(
        json!({"physicalEntries": targets.len(), "entries":columns.len(), "rowStart":starts,
        "column":columns, "targetSlot":targets,"multiplicity":multiplicity}),
    )
}

fn limits(joints: &[Node], coords: &[Coord], size: usize) -> Result<Vec<[f64; 2]>> {
    let mut bounds = vec![[f64::NEG_INFINITY, f64::INFINITY]; size];
    for (&j, c) in joints.iter().zip(coords) {
        if j.attribute("limited") == Some("false") || !j.has_attribute("range") {
            continue;
        }
        let [l, h] = vector(j, "range", [0.; 2])?;
        ensure!(l < h, "invalid range on {:?}", j.attribute("name"));
        if c.scale == 0. {
            ensure!((l..=h).contains(&c.offset), "fixed joint outside limits");
            continue;
        }
        let (x, y) = ((l - c.offset) / c.scale, (h - c.offset) / c.scale);
        let bound = &mut bounds[c.index - 7];
        *bound = [bound[0].max(x.min(y)), bound[1].min(x.max(y))];
        ensure!(
            bound[0] < bound[1],
            "incompatible limits on {:?}",
            j.attribute("name")
        );
    }
    for b in &mut bounds {
        if b[0] == f64::NEG_INFINITY {
            *b = [0., 0.]
        }
    }
    Ok(bounds)
}

pub(super) fn bindings(
    root: Node,
    parents: &[usize],
    joints: &[Node],
    initial: &[f64],
) -> Result<Value> {
    let coords = mapping(root, joints)?;
    let dependents: BTreeSet<_> = root
        .children()
        .filter(|n| n.has_tag_name("equality"))
        .flat_map(|n| n.children())
        .filter_map(|n| n.attribute("joint1"))
        .collect();
    let mut position = initial[..7].to_vec();
    for (&node, &angle) in joints.iter().zip(&initial[7..]) {
        if !dependents.contains(attr(node, "name")?) {
            position.push(angle);
        }
    }
    let size = position.len() - 7;
    let map: Vec<_> = (1..=6).chain(coords.iter().map(|c| c.index)).collect();
    let scale: Vec<_> = std::iter::repeat_n(1., 6)
        .chain(coords.iter().map(|c| c.scale))
        .collect();
    let offset: Vec<_> = coords.iter().map(|c| c.offset).collect();
    let mut data = projection(parents, &map, size + 6)?;
    data["joints"] = json!(size);
    data["coordinate"] = json!(map);
    data["multiplier"] = json!(scale);
    data["angleOffset"] = json!(offset);
    data["initialPosition"] = json!(position);
    data["jointRange"] = json!(limits(joints, &coords, size)?);
    Ok(data)
}
