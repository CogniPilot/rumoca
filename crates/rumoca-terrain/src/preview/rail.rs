//! Active tracks, elevated crossings and station facilities from OSM ways.
mod page;
mod station;
pub(crate) use page::write;

use super::{
    region::{self, Heights},
    signs::Board,
    surface::Grid,
};
use crate::{
    materials::Finish,
    mesh::{Mesh, encode},
    rules, sites,
};
use anyhow::{Context, Result};
use glam::{Vec2, Vec3};
use serde_json::{Value, json};
use std::{fs, path::Path};

type Solid = [f32; 7];
pub(super) struct Plan {
    tracks: Vec<Track>,
    buildings: Vec<station::Building>,
}
struct Track {
    points: Vec<Vec2>,
    platform: bool,
    bridge: bool,
    profile: [f32; 13],
}
struct Layers {
    slab: Mesh,
    paint: Mesh,
    iron: Mesh,
    ties: Mesh,
    solids: Vec<Solid>,
}
struct Ground<'a> {
    sample: &'a dyn Fn(Vec2) -> f32,
    min: Vec2,
    max: Vec2,
}
impl Ground<'_> {
    fn at(&self, p: Vec2) -> f32 {
        (self.sample)(p)
    }

    fn clip(&self, a: Vec2, b: Vec2) -> Option<(Vec2, Vec2)> {
        let (min, max) = (self.min, self.max);
        let (mut start, mut end) = (0f32, 1f32);
        for k in 0..2 {
            let d = b[k] - a[k];
            if d == 0. {
                // A boundary-parallel track belongs to the page on its east or south.
                if !(min[k]..=max[k]).contains(&a[k])
                    || a[k] == if k == 0 { max[k] } else { min[k] }
                {
                    return None;
                }
                continue;
            }
            let (lo, hi) = ((min[k] - a[k]) / d, (max[k] - a[k]) / d);
            start = start.max(lo.min(hi));
            end = end.min(lo.max(hi));
        }
        (end > start).then(|| (a.lerp(b, start), a.lerp(b, end)))
    }
}

fn local([lon, lat]: [f64; 2]) -> Vec2 {
    let [x, y] = sites::mercator([lon, lat]);
    Vec2::from(sites::TAPAWINGO.local(x, y))
}

impl Plan {
    pub(super) fn read(cache: &Path, footprints: &Path) -> Result<Self> {
        let mut doc: Value = serde_json::from_slice(&fs::read(cache.join("route.geojson"))?)?;
        let features = doc["features"]
            .as_array_mut()
            .context("Missing OSM features")?;
        let buildings = station::read(features, footprints)?;
        let mut tracks = Vec::new();
        for f in features {
            let p = &f["properties"];
            let platform = p["railway"] == "platform" && p["train"] != "no";
            if (p["railway"] != "rail" && !platform)
                || p["tunnel"] == "yes"
                || f["geometry"]["type"] != "LineString"
            {
                continue;
            }
            let bridge = p["bridge"].as_str().is_some_and(|s| s != "no");
            let metric = |key: &str| {
                p[key]
                    .as_str()
                    .and_then(|s| s.parse::<f64>().ok())
                    .filter(|v| v.is_finite())
                    .unwrap_or(0.)
            };
            let (gauge, width) = (metric("gauge"), metric("width"));
            let points: Vec<[f64; 2]> =
                serde_json::from_value(f["geometry"]["coordinates"].take())?;
            if let Some(line) = Track::new(
                points.into_iter().map(local).collect(),
                platform,
                bridge,
                gauge,
                width,
            ) {
                tracks.push(line);
            }
        }
        join_bridges(&mut tracks);
        Ok(Self { tracks, buildings })
    }
    pub(super) fn boards(&self) -> Vec<Board> {
        self.buildings
            .iter()
            .flat_map(station::Building::boards)
            .collect()
    }
    pub(super) fn export(
        &self,
        core: &Grid,
        outer: &Heights,
        trees: &mut Vec<[f32; 5]>,
        out: &Path,
    ) -> Result<Vec<Solid>> {
        let range = |i: i32| i as f32 * outer.step();
        let ground = Ground {
            min: Vec2::new(
                range(region::LEFT),
                -range(region::TOP + region::ROWS as i32 - 1),
            ),
            max: Vec2::new(
                range(region::LEFT + region::COLS as i32 - 1),
                -range(region::TOP),
            ),
            sample: &|p| {
                if p.abs().max_element() <= core.size / 2. {
                    core.at(p.x, -p.y)
                } else {
                    outer.at(p.x, -p.y)
                }
            },
        };
        let scene = self.draw(&ground, trees);
        super::trees::clear_structures(trees, core, &scene.solids);
        let bytes = scene.glb()?;
        if !bytes.is_empty() {
            fs::write(out.join("rail.glb"), bytes)?;
        }
        Ok(scene.solids)
    }

    fn draw(&self, ground: &Ground, trees: &mut Vec<[f32; 5]>) -> Layers {
        let mut scene = Layers {
            slab: Mesh::finished(Finish::Concrete),
            paint: Mesh::finished(Finish::Coating),
            iron: Mesh::finished(Finish::Metal),
            ties: Mesh::default(),
            solids: Vec::new(),
        };
        for line in &self.tracks {
            line.draw(ground, &mut scene, trees);
        }
        for building in &self.buildings {
            building.draw(ground, &mut scene);
        }
        scene
    }
}

impl Layers {
    fn glb(&self) -> Result<Vec<u8>> {
        let scene = self;
        let mut doc = json!({"asset":{"version":"2.0","copyright":"OpenStreetMap contributors, ODbL 1.0"},
            "scene":0,"scenes":[{"nodes":[0]}],"nodes":[{"mesh":0}],"meshes":[{"primitives":[]}]});
        let mut bin = vec![];
        scene
            .slab
            .append_solid(&mut doc, &mut bin, "Ballast and platforms");
        scene.ties.append_solid(&mut doc, &mut bin, "Sleepers");
        scene
            .iron
            .append_solid(&mut doc, &mut bin, "Rails and roofs");
        scene
            .paint
            .append_solid(&mut doc, &mut bin, "Platform markings and station trim");
        if bin.is_empty() {
            Ok(Vec::new())
        } else {
            encode(&mut doc, &bin)
        }
    }
}

// A change in tags can split a continuous elevated track over open water.
// Join matching end nodes before interpolating between the abutments.
fn join_bridges(lines: &mut Vec<Track>) {
    let mut i = 0;
    while i < lines.len() {
        if !lines[i].bridge {
            i += 1;
            continue;
        }
        let matched = (i + 1..lines.len()).find_map(|j| {
            let (a, b) = (&lines[i], &lines[j]);
            if !b.bridge || a.profile != b.profile {
                return None;
            }
            for ra in [false, true] {
                let p = if ra {
                    a.points.first()
                } else {
                    a.points.last()
                };
                if p == b.points.first() {
                    return Some((j, ra, false));
                }
                if p == b.points.last() {
                    return Some((j, ra, true));
                }
            }
            None
        });
        if let Some((j, ra, rb)) = matched {
            let mut b = lines.remove(j);
            if ra {
                lines[i].points.reverse();
            }
            if rb {
                b.points.reverse();
            }
            lines[i].points.extend(b.points.into_iter().skip(1));
        } else {
            i += 1;
        }
    }
}

fn quad(mesh: &mut Mesh, color: [f32; 3], [a, b, c, d]: [Vec3; 4]) {
    for face in [[a, b, c], [a, c, d]] {
        mesh.tri(color, face.map(|v| v.to_array()));
    }
}

struct Section {
    a: Vec3,
    b: Vec3,
    left: Vec3,
    right: Vec3,
}
impl Section {
    fn strip(&self, mesh: &mut Mesh, color: [f32; 3], lower: [f32; 2], upper: [f32; 2]) {
        let point = |p: Vec3, side: Vec3, [u, v]: [f32; 2]| p + side * u + Vec3::Z * v;
        quad(
            mesh,
            color,
            [
                point(self.a, self.left, lower),
                point(self.b, self.right, lower),
                point(self.b, self.right, upper),
                point(self.a, self.left, upper),
            ],
        );
    }

    fn draw(&self, line: &Track, scene: &mut Layers, station: f32) {
        let [
            off,
            top,
            toe,
            _,
            depth,
            pitch,
            tie,
            width,
            head,
            height,
            warning,
            pier,
            _,
        ] = line.profile;
        let color = if line.platform {
            [0.59, 0.54, 0.46]
        } else {
            [0.20, 0.17, 0.15]
        };
        self.strip(&mut scene.slab, color, [-top, 0.], [top, 0.]);
        self.strip(&mut scene.slab, color, [-toe, -depth], [-top, 0.]);
        self.strip(&mut scene.slab, color, [top, 0.], [toe, -depth]);
        let delta = (self.b - self.a).truncate();
        let length = delta.length();
        let yaw = delta.to_angle();
        if line.bridge || line.platform {
            let p = self.a.midpoint(self.b) - Vec3::Z * depth * 0.5;
            scene
                .solids
                .push([p.x, p.y, p.z, length / 2., top, depth / 2., yaw]);
        }
        if line.bridge {
            self.strip(&mut scene.slab, color, [toe, -depth], [-toe, -depth]);
            let mut at = (station / pier).ceil() * pier - station;
            while at < length {
                let p = self.a.lerp(self.b, at / length) - Vec3::Z * (depth + 5.);
                scene
                    .slab
                    .block(color, p, [Vec3::X * 1.15, Vec3::Y * 1.15, Vec3::Z * 5.]);
                scene.solids.push([p.x, p.y, p.z, 1.15, 1.15, 5., 0.]);
                at += pier;
            }
        }
        for side in [-1., 1.] {
            if line.platform {
                let x = side * (top - warning);
                self.strip(
                    &mut scene.paint,
                    [0.93, 0.60, 0.05],
                    [x - warning / 2., 0.011],
                    [x + warning / 2., 0.011],
                );
            } else {
                let (x, y) = (off * side - head / 2., off * side + head / 2.);
                self.strip(&mut scene.iron, [0.23, 0.11, 0.06], [x, 0.], [x, height]);
                self.strip(
                    &mut scene.iron,
                    [0.67, 0.65, 0.58],
                    [x, height],
                    [y, height],
                );
                self.strip(&mut scene.iron, [0.23, 0.11, 0.06], [y, height], [y, 0.]);
            }
        }
        if line.platform {
            return;
        }
        let mut at = (station / pitch).ceil() * pitch - station;
        let along = (self.b - self.a) * (width * 0.5 / length);
        while at < length {
            let t = at / length;
            let p = self.a.lerp(self.b, t) + Vec3::Z * 0.035;
            let span = self.left.lerp(self.right, t) * tie;
            quad(
                &mut scene.ties,
                [0.085, 0.053, 0.037],
                [
                    p - along - span,
                    p + along - span,
                    p + along + span,
                    p - along + span,
                ],
            );
            at += pitch;
        }
    }
}

impl Track {
    fn new(
        mut points: Vec<Vec2>,
        platform: bool,
        bridge: bool,
        gauge: f64,
        width: f64,
    ) -> Option<Self> {
        points.dedup();
        if points.len() < 2 {
            return None;
        }
        let profile = rules::rail_section::evaluate([gauge, platform.into(), bridge.into(), width])
            .map(|x| x as f32);
        Some(Self {
            points,
            platform,
            bridge,
            profile,
        })
    }

    fn draw(&self, ground: &Ground, scene: &mut Layers, trees: &mut Vec<[f32; 5]>) {
        let [_, _, toe, lift, ..] = self.profile;
        let resolution = self.profile[12];
        let start = ground.at(self.points[0]);
        let end = ground.at(*self.points.last().unwrap());
        let total: f32 = self
            .points
            .array_windows()
            .map(|[a, b]| a.distance(*b))
            .sum();
        let mut distance = 0.;
        for (i, &[from, to]) in self.points.array_windows().enumerate() {
            let origin = distance;
            distance += from.distance(to);
            let Some((a, b)) = ground.clip(from, to) else {
                continue;
            };
            let len = a.distance(b);
            if len < 0.001 {
                continue;
            }
            let dir = (b - a) / len;
            let offset = origin + from.distance(a);
            let miter = |d: Vec2| {
                let n = (dir + d.normalize_or_zero()).normalize_or_zero();
                n.perp().extend(0.) / n.dot(dir).max(0.6)
            };
            let left = miter(from - self.points[i.saturating_sub(1)]);
            let right = miter(self.points.get(i + 2).copied().unwrap_or(to) - to);
            if !self.bridge {
                trees.retain(|&[x, y, _, radius, _]| {
                    let p = Vec2::new(x, y) - a;
                    let k = dir.dot(p).clamp(0., len);
                    (p - dir * k).length_squared()
                        > (toe + super::trees::stem_clearance(radius)).powi(2)
                });
            }
            let steps = (len / resolution).ceil() as usize;
            let post = |j: usize| {
                let t = j as f32 / steps as f32;
                let p = a.lerp(b, t);
                let h = if self.bridge {
                    start + (end - start) * ((offset + t * len) / total)
                } else {
                    ground.at(p)
                };
                let side = if j == 0 {
                    left
                } else if j == steps {
                    right
                } else {
                    dir.perp().extend(0.)
                };
                (p.extend(h + lift), side)
            };
            for j in 0..steps {
                let (a, left) = post(j);
                let (b, right) = post(j + 1);
                Section { a, b, left, right }.draw(
                    self,
                    scene,
                    offset + len * j as f32 / steps as f32,
                );
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tag_breaks_over_a_channel_keep_a_single_bridge_grade() {
        let bridge = |a, b, mm| Track {
            profile: rules::rail_section::evaluate([mm, 0., 1., 0.]).map(|x| x as f32),
            platform: false,
            bridge: true,
            points: vec![Vec2::X * a, Vec2::X * b],
        };
        let mut tracks = vec![
            bridge(0., 10., 1435.),
            bridge(20., 10., 1435.),
            bridge(20., 25., 1000.),
        ];
        join_bridges(&mut tracks);
        assert_eq!(tracks.len(), 2);
        assert_eq!(tracks[0].points, [Vec2::ZERO, Vec2::X * 10., Vec2::X * 20.]);
        let [offset, _, _, _, _, _, _, _, head, ..] = tracks[1].profile;
        assert!((2. * offset - head - 1.).abs() < 0.00001);
    }

    #[test]
    fn train_station_uses_a_mapped_shell_and_ignores_abandoned_track() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let root = dir.path();
        let footprints = root.join("footprints.json");
        fs::write(
            &footprints,
            serde_json::to_vec(&json!([
                {"id":"a22","outline":[[-4.,-7.],[5.,-7.],[5.,17.],[-4.,17.]],"base":30.,"height":10.}
            ]))?,
        )?;
        fs::write(
            root.join("route.geojson"),
            serde_json::to_vec(&json!({
                "features":[
                    {"id":"a22","properties":{"building":"train_station","name":"Central"},
                     "geometry":{"type":"MultiPolygon"}},
                    {"id":"w15","properties":{"railway":"abandoned"},
                     "geometry":{"type":"LineString","coordinates":[[0.,1.],[0.,2.]]}},
                    {"id":"w16","properties":{"railway":"rail","gauge":"1000"},
                     "geometry":{"type":"LineString","coordinates":[[0.,1.],[0.,2.]]}}
                ]
            }))?,
        )?;
        let plan = Plan::read(root, &footprints)?;
        assert_eq!(plan.tracks.len(), 1);
        assert_eq!(plan.buildings.len(), 1);
        assert_eq!(plan.boards().len(), 2);
        Ok(())
    }
}
