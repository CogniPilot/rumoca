//! Resolve a whole visible roster, including shared models and capped material groups.
use super::RayHierarchy;
use crate::projection::scene_projection;
use std::collections::BTreeMap;
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

scene_projection!(selection, "ray_selection");
scene_projection!(admission, "ray_admission");

const MESH: usize = 16;

struct Mesh<'a> {
    index: u32,
    row: &'a [f64; MESH],
    groups: &'a [[f64; 3]],
    priority: u32,
    distance: f64,
    last: f64,
    threshold: f64,
    share: f64,
    rigid: bool,
}

impl<'a> Mesh<'a> {
    fn read(
        index: usize,
        row: &'a [f64; MESH],
        groups: &mut &'a [[f64; 3]],
        eye: &[f64],
    ) -> Result<Self, String> {
        let mut inputs = [0.; selection::P_LEN];
        inputs[..12].copy_from_slice(&row[..12]);
        inputs[12..].copy_from_slice(eye);
        let [priority, distance, last, threshold, share, rigid] = selection::sample(
            &inputs,
            [
                "priority",
                "distanceSquared",
                "last",
                "minimumFaces",
                "mayShare",
                "rigid",
            ],
        )?;
        let groups = groups
            .split_off(..row[13] as usize)
            .ok_or("Missing ray material groups")?;
        Ok(Self {
            index: index as u32,
            row,
            groups,
            priority: priority as u32,
            distance,
            last,
            threshold,
            share,
            rigid: rigid > 0.,
        })
    }

    fn admit(&self, plan: &mut Plan) -> Result<(), String> {
        let row = self.row;
        let key = row[14] as u32;
        let material = row[15] as u32;
        if self.rigid
            && let Some(&(finish, owner)) = plan.rigid.get(&key)
            && finish == material
        {
            plan.out.extend([self.index, owner, 0, 0, 0, 0, 0]);
            return Ok(());
        }
        let begin = plan.out.len();
        for (i, &[start, length, opacity]) in self.groups.iter().enumerate() {
            let [first, end, shared, included] = admission::sample(
                &[
                    row[0],
                    row[5],
                    self.last,
                    start,
                    length,
                    opacity,
                    row[3],
                    self.threshold,
                    self.share,
                    plan.remaining,
                    plan.scenery,
                ],
                ["start", "finish", "shared", "included"],
            )?;
            if included <= 0. {
                continue;
            }
            plan.out.extend([
                self.index,
                self.index,
                i as u32,
                first as u32,
                end as u32,
                included as u32,
                shared as u32,
            ]);
            plan.remaining -= included;
            if row[0] == 0. {
                plan.scenery -= included;
            }
        }
        if self.rigid && plan.out.len() != begin {
            plan.rigid.insert(key, (material, self.index));
        }
        Ok(())
    }
}

struct Plan {
    out: Vec<u32>,
    remaining: f64,
    scenery: f64,
    rigid: BTreeMap<u32, (u32, u32)>,
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl RayHierarchy {
    /// One row per mesh: twelve selection inputs, prior rank (-1 for new),
    /// group count and geometry/material identities. Group triples carry
    /// start, count and visible opacity. Retain ranks across visibility changes.
    pub fn plan(rows: &[f64], groups: &[f64], view: &[f64]) -> Result<Vec<u32>, String> {
        let (rows, tail) = rows.as_chunks::<MESH>();
        let (mut groups, rest) = groups.as_chunks::<3>();
        if !tail.is_empty() || !rest.is_empty() || view.len() != 5 {
            return Err("Invalid ray selection layout".into());
        }
        let mut meshes = rows
            .iter()
            .enumerate()
            .map(|(index, row)| Mesh::read(index, row, &mut groups, &view[..3]))
            .collect::<Result<Vec<_>, _>>()?;
        if !groups.is_empty() {
            return Err("Unused ray material groups".into());
        }
        // Old ranks never change. New meshes take the next ranks in distance
        // order, retaining traversal order at equal distances.
        meshes.sort_by(|a, b| match (a.row[12] < 0., b.row[12] < 0.) {
            (true, true) => a.distance.total_cmp(&b.distance),
            (false, false) => a.row[12].total_cmp(&b.row[12]),
            (a, b) => a.cmp(&b),
        });
        let mut plan = Plan {
            out: vec![0, 0],
            remaining: view[3],
            scenery: view[4],
            rigid: BTreeMap::new(),
        };
        plan.out
            .extend(meshes.iter().filter(|m| m.row[12] < 0.).map(|m| m.index));
        plan.out[1] = (plan.out.len() - 2) as u32;
        meshes.sort_by_key(|m| std::cmp::Reverse(m.priority));
        for mesh in meshes {
            mesh.admit(&mut plan)?;
        }
        plan.out[0] = (view[3] - plan.remaining) as u32;
        Ok(plan.out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stable_ranks_and_capped_draw_ranges_survive_camera_motion() {
        let mut first = [
            0.,
            0.,
            0.,
            1.,
            0.,
            3.,
            f64::INFINITY,
            9.,
            0.,
            10.,
            0.,
            0.,
            -1.,
            1.,
            1.,
            2.,
        ];
        let mut second = first;
        second[9] = 20.;
        let group = [0., f64::INFINITY, 1.];
        let groups = [group, group];
        let view = [0., 0., 0., 2., 1.];
        let initial =
            RayHierarchy::plan(&[first, second].concat(), groups.as_flattened(), &view).unwrap();
        assert_eq!(initial, [1, 2, 0, 1, 0, 0, 0, 3, 9, 1, 0]);
        first[12] = 0.;
        second[12] = 1.;
        let mut moved = view;
        moved[0] = 20.;
        let rows = [second, first];
        let next = RayHierarchy::plan(rows.as_flattened(), groups.as_flattened(), &moved).unwrap();
        assert_eq!(next, [1, 0, 1, 1, 0, 3, 9, 1, 0]);
        assert!(RayHierarchy::plan(rows.as_flattened(), &group, &view).is_err());
        assert!(RayHierarchy::plan(&first, groups.as_flattened(), &view).is_err());
    }
}
