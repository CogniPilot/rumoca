// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use crate::assembly::Joint;
use anyhow::{Context, Result, ensure};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Debug)]
pub struct Packed {
    pub starts: Vec<usize>,
    pub columns: Vec<usize>,
    pub targets: Vec<usize>,
    pub multiplicity: Vec<f64>,
}

// One-based packed storage, including the six floating-base velocities.
fn pattern(parents: &[usize], map: &[usize], size: usize) -> Result<Vec<Vec<usize>>> {
    let mut rows = vec![BTreeSet::new(); size];
    for (full, &i) in map.iter().enumerate() {
        let mut ancestor = full + 1;
        while ancestor > 0 {
            let j = map[ancestor - 1];
            rows[i.max(j) - 1].insert(i.min(j));
            ancestor = if ancestor <= 6 {
                ancestor - 1
            } else {
                parents[ancestor - 6] + 5
            };
        }
    }
    let rows: Vec<Vec<_>> = rows
        .into_iter()
        .map(|row| row.into_iter().collect())
        .collect();
    for (i, row) in rows.iter().enumerate() {
        ensure!(row.last() == Some(&(i + 1)), "missing diagonal");
        if row.len() > 1 {
            ensure!(
                rows[row[row.len() - 2] - 1] == row[..row.len() - 1],
                "coupled inertia is not ancestor closed at row {}",
                i + 1
            );
        }
    }
    Ok(rows)
}

pub fn projection(parents: &[usize], map: &[usize], size: usize) -> Result<Packed> {
    ensure!(
        parents.first() == Some(&0)
            && parents
                .iter()
                .enumerate()
                .skip(1)
                .all(|(i, &p)| p > 0 && p <= i),
        "expected one root with parent-first children"
    );
    ensure!(
        size >= 6
            && size <= map.len()
            && map.len() == parents.len() + 5
            && map.iter().all(|&n| n > 0 && n <= size),
        "invalid projection shape"
    );
    let full = pattern(parents, &(1..=map.len()).collect::<Vec<_>>(), map.len())?;
    let rows = pattern(parents, map, size)?;
    let mut starts = vec![1];
    let mut columns = Vec::new();
    for row in &rows {
        columns.extend_from_slice(row);
        starts.push(columns.len() + 1);
    }
    let mut targets = Vec::new();
    let mut multiplicity = Vec::new();
    for (i, row) in full.iter().enumerate() {
        for &col in row {
            let (a, b) = (map[i], map[col - 1]);
            let index = a.max(b) - 1;
            let slot = rows[index]
                .binary_search(&a.min(b))
                .ok()
                .context("missing projection slot")?;
            targets.push(starts[index] + slot);
            multiplicity.push(if i + 1 != col && a == b { 2.0 } else { 1.0 });
        }
    }

    Ok(Packed {
        starts,
        columns,
        targets,
        multiplicity,
    })
}

#[derive(Debug)]
pub(crate) struct Coordinates {
    pub packed: Packed,
    pub map: Vec<usize>,
    pub scale: Vec<f64>,
    pub offset: Vec<f64>,
    pub positions: Vec<f64>,
    pub ranges: Vec<[f64; 2]>,
}

fn resolve<'a>(
    joint: &'a Joint,
    by_name: &BTreeMap<&str, &'a Joint>,
) -> Result<(&'a str, f64, f64)> {
    let mut link = joint;
    let (mut scale, mut offset) = (1., 0.);
    let mut seen = BTreeSet::new();
    while let Some(ref c) = link.coupling {
        ensure!(
            seen.insert(link.name.as_str()),
            "cyclic joint mimic at {}",
            link.name
        );
        offset += scale * c.offset;
        scale *= c.scale;
        link = by_name
            .get(c.source.as_str())
            .with_context(|| format!("unknown mimic source {}", c.source))?;
    }
    Ok((&link.name, scale, offset))
}

pub(crate) fn independent(parents: &[usize], joints: &[Joint]) -> Result<Coordinates> {
    let by_name: BTreeMap<_, _> = joints.iter().map(|j| (j.name.as_str(), j)).collect();
    ensure!(by_name.len() == joints.len(), "duplicate joint names");
    let free: Vec<_> = joints.iter().filter(|j| j.coupling.is_none()).collect();
    let ids: BTreeMap<_, _> = free
        .iter()
        .enumerate()
        .map(|(i, j)| (j.name.as_str(), i))
        .collect();
    let mut map: Vec<_> = (1..=6).collect();
    let mut scale = vec![1.; 6];
    let mut offset = Vec::new();
    let mut limits = vec![None::<[f64; 2]>; free.len()];
    for joint in joints {
        let (name, s, b) = resolve(joint, &by_name)?;
        let i = ids[name];
        map.push(i + 7);
        scale.push(s);
        offset.push(b);
        if let Some([lo, hi]) = joint.range {
            ensure!(lo < hi, "invalid range for {}", joint.name);
            if s == 0. {
                ensure!((lo..=hi).contains(&b), "fixed mimic outside limits");
                continue;
            }
            let (x, y) = ((lo - b) / s, (hi - b) / s);
            let [l, h] = limits[i].unwrap_or([x.min(y), x.max(y)]);
            limits[i] = Some([l.max(x.min(y)), h.min(x.max(y))]);
        }
    }
    ensure!(
        limits.iter().flatten().all(|[a, b]| a < b),
        "incompatible mimic limits"
    );
    let packed = projection(parents, &map, free.len() + 6)?;
    let positions = free.iter().map(|j| j.position).collect();
    let ranges = limits.into_iter().map(|r| r.unwrap_or([0., 0.])).collect();
    Ok(Coordinates {
        packed,
        map,
        scale,
        offset,
        positions,
        ranges,
    })
}
