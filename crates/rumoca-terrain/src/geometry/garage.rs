//! Shared survey, streamed LOD and collision projection of a parking structure.
use crate::{materials::Finish, mesh::Batch, rules::*};
use anyhow::{Result, ensure};
use glam::{DVec2, DVec3};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::sync::OnceLock;

#[derive(Clone, Copy, Serialize, Deserialize)]
pub(crate) struct Frame {
    pub(crate) origin: [f64; 3],
    pub(crate) along: [f64; 2],
    pub(crate) length: f64,
    pub(crate) span: f64,
    pub(crate) height: f64,
    #[serde(default)]
    pub(crate) road: f64,
}

pub(crate) struct Plan {
    pub(crate) frame: Frame,
    pub(crate) levels: f64,
    pub(crate) pitch: f64,
    pub(crate) turn: f64,
    pub(crate) entry: f64,
    pub(crate) run: f64,
    pub(crate) bays: f64,
    pub(crate) entry_length: f64,
    pub(crate) entry_width: f64,
    pub(crate) road: f64,
}

#[derive(Default)]
pub(crate) struct Scene {
    detail: Detail,
    pub(crate) concrete: Batch,
    pub(crate) distant: Batch,
    pub(crate) paint: Batch,
    pub(crate) lamps: Batch,
    pub(crate) lights: Vec<[f64; 8]>,
    pub(crate) decks: Vec<[f64; 9]>,
    pub(crate) obstacles: Vec<[f32; 7]>,
    pub(crate) starts: Vec<[f64; 4]>,
}

#[derive(Default, PartialEq, Clone, Copy)]
enum Detail {
    #[default]
    Survey,
    Far,
    Near,
    Contacts,
}

fn weights() -> [f64; 7] {
    static NETWORK: OnceLock<[f64; 7]> = OnceLock::new();
    *NETWORK.get_or_init(train)
}

fn train() -> [f64; 7] {
    let mut weights = [0.; 7];
    for i in 1..=garage_training::evaluate([0.])[0] as usize {
        let [_, height, target, rate] = garage_training::evaluate([i as f64]);
        let [a, b, c, d, e, f, k] = weights;
        let [_, rest @ ..] = garage_estimate::evaluate([height, target, rate, a, b, c, d, e, f, k]);
        weights = rest;
    }
    weights
}

fn rows<const N: usize>(eval: impl Fn(f64) -> [f64; N]) -> impl Iterator<Item = [f64; N]> {
    let first = eval(1.);
    std::iter::once(first).chain((2..=first[0] as usize).map(move |i| eval(i as f64)))
}

impl Frame {
    pub(crate) fn point(&self, x: f64, y: f64, z: f64) -> DVec3 {
        let u = DVec2::from_array(self.along);
        DVec3::from_array(self.origin) + (u * x + u.perp() * y).extend(z)
    }

    pub(crate) fn plan(self) -> Result<Plan> {
        let weights = weights();
        let [a, b, c, d, e, f, k] = weights;
        let [prediction, ..] =
            garage_estimate::evaluate([self.height, 0., 0., a, b, c, d, e, f, k]);
        let [
            levels,
            pitch,
            turn,
            entry,
            run,
            bays,
            entry_length,
            entry_width,
        ] = garage_plan::evaluate([self.length, self.span, self.height, prediction]);
        ensure!(
            self.length <= 512.
                && self.span <= 512.
                && self.height <= 96.
                && self.road.abs() <= 64.
                && garage_fit::evaluate([self.length, self.span, self.height])[0] > 0.
                && (DVec2::from_array(self.along).length_squared() - 1.).abs() < 1e-5,
            "Invalid garage footprint"
        );
        let road = self.road;
        Ok(Plan {
            frame: self,
            levels,
            pitch,
            turn,
            entry,
            run,
            bays,
            entry_length,
            entry_width,
            road,
        })
    }
}

impl Plan {
    fn vertex(&self, p: DVec3, nz: f64, tint: [f32; 3]) -> ([f32; 3], [f32; 4]) {
        let f = &self.frame;
        let [x, y, z] = p.to_array();
        let [sky] = garage_exposure::evaluate([
            f.length,
            f.span,
            self.turn,
            self.entry,
            self.levels * self.pitch,
            x,
            y,
            z,
            nz,
        ]);
        let [r, g, b] = tint;
        (f.point(x, y, z).as_vec3().to_array(), [r, g, b, sky as f32])
    }

    // Subdivide large faces for interpolated sky visibility. Keep shared edges in
    // local double precision until UVs and the ENU position are ready to pack.
    fn face(
        &self,
        batch: &mut Batch,
        tint: [f32; 3],
        textured: bool,
        detail: Detail,
        p: DVec3,
        u: DVec3,
        v: DVec3,
    ) {
        let nz = u.cross(v).normalize().z;
        let cuts = |v: DVec3| match detail {
            Detail::Survey => (v.length() / 1.5).ceil() as usize,
            Detail::Near => (v.length() / 6.).ceil() as usize,
            _ => 1,
        };
        let cols = cuts(u);
        let rows = cuts(v);
        let vertex = |i: usize, j: usize| {
            self.vertex(
                p + u * (2. * i as f64 / cols as f64 - 1.) + v * (2. * j as f64 / rows as f64 - 1.),
                nz,
                tint,
            )
        };
        for j in 0..rows {
            for i in 0..cols {
                let a = vertex(i, j);
                let b = vertex(i + 1, j);
                let c = vertex(i + 1, j + 1);
                let d = vertex(i, j + 1);
                for tri in [[a, b, c], [a, c, d]] {
                    batch.vertices_rgba(tri.map(|v| v.1), tri.map(|v| v.0), textured);
                }
            }
        }
    }

    fn piece(
        &self,
        scene: &mut Scene,
        id: f64,
        centre: [f64; 3],
        size: [f64; 3],
        grade: f64,
        angle: f64,
    ) {
        if scene.detail == Detail::Contacts || scene.detail == Detail::Far && id > 2. {
            return;
        }
        let u = DVec2::X;
        let (s, c) = angle.sin_cos();
        let along = u.extend(grade);
        let across = u.perp().extend(0.);
        let [dx, dy, dz] = size;
        let axes = [
            (along * c + across * s) * (dx / 2.),
            (across * c - along * s) * (dy / 2.),
            DVec3::Z * (dz / 2.),
        ];

        let tint = garage_material::evaluate([id]).map(|v| v as f32);
        let concrete = id < 2.5;
        let batch = if scene.detail == Detail::Far {
            &mut scene.distant
        } else if concrete {
            &mut scene.concrete
        } else if id == 5. {
            &mut scene.lamps
        } else {
            &mut scene.paint
        };
        for i in 0..3 {
            let [a, b, n] = [i, (i + 1) % 3, (i + 2) % 3].map(|k| axes[k]);
            for sign in [-1., 1.] {
                self.face(
                    batch,
                    tint,
                    concrete && scene.detail != Detail::Far,
                    scene.detail,
                    DVec3::from_array(centre) + n * sign,
                    a * sign,
                    b,
                );
            }
        }
    }

    fn wall(
        &self,
        scene: &mut Scene,
        material: f64,
        centre: [f64; 3],
        size: [f64; 3],
        grade: f64,
        solid: bool,
    ) {
        if material <= 0. {
            return;
        }
        self.piece(scene, material, centre, size, grade, 0.);
        if solid && matches!(scene.detail, Detail::Survey | Detail::Contacts) {
            let [x, y, z] = centre;
            let [e, n, h] = self.frame.point(x, y, z).to_array();
            let [dx, dy, dz] = size;
            let [u, v] = self.frame.along;
            scene.obstacles.push(
                [
                    e,
                    n,
                    h,
                    dx / 2.,
                    dy / 2.,
                    (dz + dx * grade.abs()) / 2.,
                    v.atan2(u),
                ]
                .map(|v| v as f32),
            );
        }
    }
}

impl Plan {
    fn floors(&self, scene: &mut Scene, storey: f64) {
        let f = &self.frame;
        let decks = rows(|i| {
            garage_deck::evaluate([
                f.length,
                f.span,
                self.levels,
                self.pitch,
                self.turn,
                self.entry,
                self.run,
                self.entry_length,
                self.entry_width,
                storey,
                i,
                self.road,
            ])
        });
        for [_, active, x, y, z, dx, dy, dz, grade] in decks {
            if active <= 0. {
                continue;
            }
            self.piece(scene, 1., [x, y, z - dz / 2.], [dx, dy, dz], grade, 0.);
            if scene.detail == Detail::Contacts {
                for [_, station, rise, run, depth] in
                    rows(|index| garage_slab::evaluate([dx, dz, grade, index]))
                {
                    self.wall(
                        scene,
                        1.,
                        [x + station, y, z + rise],
                        [run, dy, depth],
                        0.,
                        true,
                    );
                }
            }
            let [e, n, h] = f.point(x, y, z).to_array();
            let [u, v] = f.along;
            scene
                .decks
                .push([e, n, h, u, v, dx / 2., dy / 2., grade, dz]);
        }
        let edges = rows(|i| {
            garage_edge::evaluate([
                f.length, f.span, self.pitch, self.entry, self.run, storey, i,
            ])
        });
        for [_, x, y, z, dx, dy, dz, id] in edges {
            self.wall(scene, id, [x, y, z], [dx, dy, dz], 0., true);
        }
    }

    fn end_frame(&self, scene: &mut Scene, storey: f64, side: f64) {
        let pieces = rows(|i| {
            garage_end_frame::evaluate([
                self.frame.length,
                self.frame.span,
                self.pitch,
                self.turn,
                self.entry,
                self.entry_width,
                storey,
                side,
                i,
            ])
        });
        for [_, id, solid, x, y, z, dx, dy, dz] in pieces {
            self.wall(scene, id, [x, y, z], [dx, dy, dz], 0., solid > 0.);
        }
    }

    fn aisle(&self, scene: &mut Scene, storey: f64, side: f64) {
        let f = &self.frame;
        for station in 0..=self.bays as usize {
            let parts = rows(|i| {
                garage_bay::evaluate([
                    f.length,
                    f.span,
                    self.levels,
                    self.pitch,
                    self.turn,
                    self.entry,
                    self.run,
                    self.bays,
                    storey,
                    station as f64,
                    side,
                    i,
                ])
            });
            for [_, id, solid, x, y, z, dx, dy, dz, grade] in parts {
                if scene.detail == Detail::Far && (solid <= 0. || grade != 0.) {
                    continue;
                }
                self.wall(scene, id, [x, y, z], [dx, dy, dz], grade, solid > 0.);
            }
        }
        if matches!(scene.detail, Detail::Far | Detail::Contacts) {
            return;
        }
        let fixtures = rows(|i| {
            garage_fixture::evaluate([
                self.entry,
                self.turn,
                self.run,
                self.levels,
                storey,
                self.pitch,
                side,
                i,
            ])
        });
        for [_, id, x, y, z, dx, dy, dz, grade, angle, radius, power] in fixtures {
            if id <= 0. {
                continue;
            }
            if power > 0. {
                let [e, n, h] = f.point(x, y, z - dz / 2.).to_array();
                let [r, g, b] = garage_material::evaluate([id]);
                scene.lights.push([e, n, h, radius, power, r, g, b]);
            }
            self.piece(scene, id, [x, y, z], [dx, dy, dz], grade, angle);
        }
    }

    pub(crate) fn draw(&self, scene: &mut Scene) {
        for floor in 0..=self.levels as usize {
            self.floors(scene, floor as f64);
            for side in [-1., 1.] {
                if floor < self.levels as usize {
                    self.end_frame(scene, floor as f64, side);
                }
                self.aisle(scene, floor as f64, side);
            }
        }
        let [e, n, h] = self.frame.point(3.6, self.entry, 0.).to_array();
        let [u, v] = self.frame.along;
        scene.starts.push([e, n, h, u.atan2(v)]);
    }
}

impl Frame {
    pub(crate) fn render(self, scene: &mut Scene, near: bool) -> Result<()> {
        scene.detail = if near { Detail::Near } else { Detail::Far };
        self.plan()?.draw(scene);
        Ok(())
    }

    #[cfg(terrain_survey)]
    pub(crate) fn obstacles(self, boxes: &mut Vec<[f32; 7]>) -> Result<()> {
        let mut scene = Scene {
            detail: Detail::Contacts,
            ..Default::default()
        };
        self.plan()?.draw(&mut scene);
        boxes.extend(scene.obstacles);
        Ok(())
    }
}

impl Scene {
    pub(crate) fn append(&self, doc: &mut Value, bytes: &mut Vec<u8>) {
        self.distant
            .append(doc, bytes, None, "Exterior concrete garage", 0.88);
        self.concrete.append(
            doc,
            bytes,
            Some(Finish::Concrete),
            "Interior concrete garage",
            1.,
        );
        self.paint
            .append(doc, bytes, None, "Interior traffic paint", 0.63);
        self.lamps
            .append(doc, bytes, None, "Interior garage strips", 0.42);
        if !self.lights.is_empty() {
            let mat = doc["materials"].as_array_mut().unwrap().last_mut().unwrap();
            mat["emissiveFactor"] = json!(garage_material::evaluate([5.]));
            doc["scenes"][0]["extras"]["roomLights"] = json!(self.lights);
        }
    }
}

#[cfg(test)]
mod barrier_tests {
    use super::*;

    #[test]
    fn garage_walls_meet_at_corners_without_covering_slabs_or_entry_lanes() {
        let [_, pitch, _, entry, run, _, _, width] = garage_plan::evaluate([48., 26., 6.2, 2.]);
        for floor in [0., 1., 2.] {
            let edge = |i| garage_edge::evaluate([48., 26., pitch, entry, run, floor, i]);
            for [_, _, _, z, _, _, dz, _] in rows(edge) {
                assert!((z - dz / 2. - floor * pitch).abs() < 1e-8);
            }
            let [_, x, _, _, dx, ..] = edge(1.);
            let [_, rear, _, _, rear_dx, ..] = edge(3.);
            let [_, front, lo, _, front_dx, lo_dy, ..] = edge(4.);
            let [_, _, hi, _, _, hi_dy, ..] = edge(5.);
            assert!((x - dx / 2. - front - front_dx / 2.).abs() < 1e-8);
            assert!((x + dx / 2. - rear + rear_dx / 2.).abs() < 1e-8);
            if floor == 0. {
                assert!(lo + lo_dy / 2. <= entry - width / 2.);
                assert!(hi - hi_dy / 2. >= entry + width / 2.);
            }
        }
    }

    #[test]
    fn garage_ramp_guards_follow_the_grade_clear_of_level_guards_and_two_lanes() {
        let [levels, pitch, turn, entry, run, bays, len, width] =
            garage_plan::evaluate([84., 34., 15.5, 5.]);
        let [_, _, x, _, z, _, dy, slab, grade] = garage_deck::evaluate([
            84., 34., levels, pitch, turn, entry, run, len, width, 0., 5., 0.,
        ]);
        for (side, index) in [(-1., 6.), (1., 7.)] {
            let [_, _, y, _, _, wall, ..] =
                garage_edge::evaluate([84., 34., pitch, entry, run, 1., index]);
            assert!((y - entry).abs() - wall / 2. > dy / 2.);
            let bay = |i| {
                garage_bay::evaluate([
                    84., 34., levels, pitch, turn, entry, run, bays, 0., 0., side, i,
                ])
            };
            let [_, _, _, gx, gy, gz, _, w, h, rise] = bay(5.);
            let inner = (gy - entry).abs() - w / 2.;
            assert!(inner >= 3. && inner + w < dy / 2.);
            assert!((rise - grade).abs() < 1e-8);
            assert!((gz - h / 2. - z - grade * (gx - x)).abs() < 1e-8);
            let [_, _, _, _, py, pz, _, pw, ph, _] = bay(4.);
            assert!((py - entry).abs() - pw / 2. > inner);
            assert!((pz + ph / 2. - (pitch - slab)).abs() < 1e-8);
        }
    }
}
