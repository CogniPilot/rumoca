//! One exterior frame shared by the facade, the room and the navigation metadata.
use super::{Bays, Building, Draw, Facade, Finish, Layer, Point, Style, WALL_DROP, quad};
use crate::rules::{house_dressing, house_pane, house_windows};
use serde::{Deserialize, Serialize};

/// Right-handed ENU coordinates in survey metres. Positive local Y points
/// into the building. The origin is on the street wall at finished floor.
#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct House {
    pub origin: Point,
    pub along: [f32; 2],
    pub width: f32,
    pub depth: f32,
    pub height: f32,
    pub thickness: f32,
    pub door: f32,
    pub door_width: f32,
    pub door_height: f32,
    pub window: f32,
    pub window_width: f32,
    pub window_height: f32,
    pub sill: f32,
    #[serde(default = "ground_only")]
    pub storeys: usize,
    #[serde(default)]
    pub upper_floor: f32,
    #[serde(default)]
    pub upper_height: f32,
    #[serde(default)]
    pub bays: Vec<Opening>,
}

fn ground_only() -> usize {
    1
}

/// Sealed transparent panes. Face zero is the front, followed by the right,
/// rear and left walls. X follows each exterior face from left to right.
#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
pub(crate) struct Opening {
    pub face: usize,
    pub x: f32,
    pub sill: f32,
    pub width: f32,
    pub height: f32,
}

#[derive(Clone, Copy)]
struct Portal {
    center: f32,
    half: f32,
    low: f32,
    high: f32,
}

impl House {
    pub(super) fn plan(
        b: &Building,
        sides: &[Facade; 4],
        entry: usize,
        eaves: f32,
        near: bool,
        streamed: bool,
    ) -> Option<Self> {
        if !near || b.style != Style::House || b.layer != Layer::Whole {
            return None;
        }
        let [x, y] = b.street.unwrap_or_default();
        let front = sides[entry];
        let width = front.width;
        let depth = sides[(entry + 1) % 4].width;
        let [e, n, _] = front.point(width / 2., -depth / 2., 0.);
        let [a, c, _] = front.point(width / 2., 0., 0.);
        let [dx, dy] = front.along;
        let approach = (x - a) * dy - (y - c) * dx;
        let sideways = (x - a) * dx + (y - c) * dy;
        let Bays { door, columns, .. } = Bays::new(b.style, width, eaves);
        let [
            enabled,
            lift,
            height,
            thickness,
            door_width,
            door_height,
            window,
            window_width,
            window_height,
            sill,
        ] = crate::rules::open_house::evaluate(
            [
                f32::from(streamed),
                f32::from(b.street.is_some()),
                width,
                depth,
                eaves,
                e,
                n,
                approach,
                sideways,
                columns as f32,
                door,
            ]
            .map(f64::from),
        )
        .map(|x| x as f32);
        if enabled <= 0. {
            return None;
        }
        let [storeys, height, upper_floor, upper_height] =
            house_windows::evaluate([width, depth, eaves, lift, height].map(f64::from))
                .map(|v| v as f32);
        Some(Self {
            origin: front.point(0., 0., lift),
            along: front.along,
            width,
            depth,
            height,
            thickness,
            door,
            door_width,
            door_height,
            window,
            window_width,
            window_height,
            sill,
            storeys: storeys as usize,
            upper_floor,
            upper_height,
            bays: Vec::new(),
        })
    }

    #[cfg(terrain_survey)]
    pub(crate) fn clear_crowns(houses: &[House], trees: &mut Vec<[f32; 5]>) {
        trees.retain_mut(|tree| {
            let [east, north, _, radius, _] = *tree;
            for h in houses {
                let [u, v] = h.along;
                let (dx, dy) = (east - h.origin[0], north - h.origin[1]);
                let (x, y) = (dx * u + dy * v, dy * u - dx * v);
                let [available] = crate::rules::house_crown::evaluate(
                    [
                        x,
                        y,
                        h.width,
                        h.depth,
                        h.door,
                        h.door_width,
                        h.window,
                        h.window_width,
                        tree[3],
                    ]
                    .map(f64::from),
                );
                tree[3] = available as f32;
            }
            crate::rules::house_clearance::evaluate([radius.into(), tree[3].into()])[0] > 0.
        });
    }

    pub(crate) fn point(&self, x: f32, y: f32, z: f32) -> Point {
        let [u, v] = self.along;
        [
            self.origin[0] + x * u - y * v,
            self.origin[1] + x * v + y * u,
            self.origin[2] + z,
        ]
    }

    pub(super) fn enclose(&self, draw: &mut Draw<'_>) {
        let t = self.thickness;
        let x = self.width - t;
        let y = self.depth - t;
        let slab = |z| [[t, t], [x, t], [x, y], [t, y]].map(|[u, v]| self.point(u, v, z));
        quad(draw, Finish::Floor, slab(0.));
        if self.storeys == 1 {
            let mut ceiling = slab(self.height);
            ceiling.reverse();
            quad(draw, Finish::Plaster, ceiling);
        }
    }

    pub(super) fn wall(
        &mut self,
        draw: &mut Draw<'_>,
        wall: Facade,
        index: usize,
        b: &Building,
        eaves: f32,
    ) {
        let floor = self.origin[2] - b.base;
        let window = Portal {
            center: self.window,
            half: self.window_width / 2.,
            low: floor + self.sill,
            high: floor + self.sill + self.window_height,
        };
        let door = Portal {
            center: if index == 0 {
                self.door
            } else {
                self.width - self.door
            },
            half: self.door_width / 2.,
            low: floor,
            high: floor + self.door_height,
        };
        let columns = Bays::new(b.style, wall.width, eaves).columns;
        for level in 0..self.storeys {
            let mut cuts = match (level, index) {
                (0, 0) => vec![window, door],
                (0, 2) => vec![door],
                _ => vec![],
            };
            let (base, height) = if level == 0 {
                (0., self.height)
            } else {
                (self.upper_floor, self.upper_height)
            };
            let panes = (0..columns)
                .map(|col| {
                    house_pane::evaluate(
                        [
                            index as f32,
                            wall.width,
                            columns as f32,
                            col as f32,
                            level as f32,
                            base,
                            height,
                            self.door,
                            self.door_width,
                            self.window,
                            self.window_width,
                            (b.seed % 8192) as f32,
                        ]
                        .map(f64::from),
                    )
                    .map(|v| v as f32)
                })
                .filter(|pane| pane[0] > 0.)
                .collect::<Vec<_>>();
            for [_, x, sill, width, h, r, g, blue, alpha, shade] in panes {
                self.bays.push(Opening {
                    face: index,
                    x,
                    sill,
                    width,
                    height: h,
                });
                let pane = Portal {
                    center: x,
                    half: width / 2.,
                    low: floor + sill,
                    high: floor + sill + h,
                };
                cuts.push(pane);
                pane.dress(draw, &wall, self.thickness, [r, g, blue, alpha], shade);
            }
            cuts.sort_by(|a, b| a.center.total_cmp(&b.center));
            let low = if level == 0 { -WALL_DROP } else { floor + base };
            let high = if level + 1 == self.storeys {
                eaves
            } else {
                floor + self.upper_floor
            };
            wall.face(draw, &cuts, 0., low, high);
            wall.face(
                draw,
                &cuts,
                self.thickness,
                floor + base,
                floor + base + height,
            );
            self.reveals(draw, &wall, &cuts);
        }
    }

    fn reveals(&self, draw: &mut Draw<'_>, wall: &Facade, cuts: &[Portal]) {
        let t = self.thickness;
        for &Portal {
            center,
            half,
            low,
            high,
        } in cuts
        {
            wall.reveal(draw, center, half, low, high, -t);
            let front = wall.panel(center, half, low, high, 0.);
            let rear = wall.panel(center, half, low, high, -t);
            quad(draw, Finish::Trim, [front[0], front[1], rear[1], rear[0]]);
        }
    }
}

impl Portal {
    fn dress(&self, draw: &mut Draw<'_>, wall: &Facade, t: f32, rgba: [f32; 4], shade: f32) {
        let section = |index: usize, side: f32| {
            house_dressing::evaluate(
                [
                    self.half * 2.,
                    self.high - self.low,
                    t,
                    shade,
                    index as f32,
                    side,
                ]
                .map(f64::from),
            )
            .map(|v| v as f32)
        };
        let [count, _, _, depth, ..] = section(1, -1.);
        quad(
            draw,
            Finish::Pane(rgba),
            wall.panel(self.center, self.half, self.low, self.high, -depth - 0.004),
        );
        for side in [-1., 1.] {
            for index in 1..=count as usize {
                let [_, material, x, y, z, w, h, r, g, b] = section(index, side);
                let finish = match material as u8 {
                    1 => Finish::Trim,
                    2 => Finish::Curtain([r, g, b]),
                    _ => continue,
                };
                let mid = self.low + z;
                let mut pts = wall.panel(self.center + x, w / 2., mid - h / 2., mid + h / 2., -y);
                quad(draw, finish, pts);
                pts.reverse();
                quad(draw, finish, pts);
            }
        }
    }
}

impl Facade {
    /// Cut both skins at the same jambs. A reversed inner winding makes the
    /// room opaque from inside without a second material or double-sided draw.
    fn face(&self, draw: &mut Draw<'_>, cuts: &[Portal], inset: f32, bottom: f32, top: f32) {
        let mut strip = |a: f32, b: f32, low: f32, high: f32| {
            if high <= low || b <= a {
                return;
            }
            let mut points = self.panel((a + b) / 2., (b - a) / 2., low, high, -inset);
            let finish = if inset > 0. {
                points.reverse();
                Finish::Plaster
            } else {
                Finish::Cladding
            };
            quad(draw, finish, points);
        };
        let mut left = inset;
        for p in cuts {
            let (a, b) = (p.center - p.half, p.center + p.half);
            strip(left, a, bottom, top);
            strip(a, b, bottom, p.low);
            strip(a, b, p.high, top);
            left = b;
        }
        strip(left, self.width - inset, bottom, top);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::geometry::{Mesh, Palette, Triangle, building, house, rectangle};
    use glam::Vec3;

    fn fixture() -> Building {
        Building {
            outline: vec![[0., 0.], [14., 0.], [14., 10.], [0., 10.]],
            street: Some([7., -12.]),
            holes: vec![],
            base: 187.,
            layer: Layer::Whole,
            height: 6.4,
            rise: 2.1,
            colors: Palette::default(),
            style: Style::House,
            roof: [0.24; 3],
            seed: 33,
        }
    }

    fn crosses(start: Point, end: Point, face: Triangle) -> bool {
        let [a, b, c] = face.map(Vec3::from);
        let (u, v) = (b - a, c - a);
        let ray = Vec3::from(end) - Vec3::from(start);
        let origin = Vec3::from(start) - a;
        let p = ray.cross(v);
        let det = u.dot(p);
        if det.abs() < 1e-7 {
            return false;
        }
        let q = origin.cross(u);
        let x = origin.dot(p) / det;
        let y = ray.dot(q) / det;
        x >= 0. && y >= 0. && x + y <= 1. && (0.0..=1.0).contains(&(v.dot(q) / det))
    }

    #[test]
    fn doors_and_window_clear_both_skins_and_keep_a_solid_floor_ceiling_and_pier() {
        let mut b = fixture();
        for street in [[7., -12.], [27., 5.], [7., 20.], [-10., 5.]] {
            b.street = Some(street);
            let corners = b
                .outline
                .as_array::<4>()
                .unwrap()
                .map(|[x, y]| [x, y, b.base]);
            let (front, span) = rectangle(corners).unwrap();
            let mut faces = Vec::new();
            let h = house(
                &mut |_, face| faces.push(face),
                &b,
                front,
                span,
                true,
                false,
            )
            .unwrap();
            let blocked = |a, b| faces.iter().any(|face| crosses(a, b, *face));
            let passage = |x, y, z| blocked(h.point(x, -1., z), h.point(x, y, z));
            assert!(h.door_width >= 1.65 && h.window_width >= 1.65 && h.window_height >= 1.4);
            for (dx, dz) in [-0.82, 0., 0.82]
                .into_iter()
                .flat_map(|x| [(x, 0.01), (x, 1.4)])
            {
                assert!(!passage(h.door + dx, h.depth + 1., dz));
                assert!(!passage(h.window + dx, 1., h.sill + dz));
            }
            assert!(passage(h.window, 1., h.sill - 0.1));
            assert!(passage(h.window, h.depth + 1., h.sill + 0.5));
            assert!(passage(0.4, 1., 1.));
            let center = h.point(h.door, 1., 1.);
            assert!(blocked(center, h.point(h.door, 1., -0.2)));
            assert!(blocked(center, h.point(h.door, 1., h.height + 0.2)));
        }
    }

    #[test]
    fn tall_houses_have_glazed_rooms_above_clear_entryways() {
        let mut b = fixture();
        b.height = 8.8;
        let corners = b
            .outline
            .as_array::<4>()
            .unwrap()
            .map(|[x, y]| [x, y, b.base]);
        let (front, span) = rectangle(corners).unwrap();
        let mut faces = Vec::new();
        let h = house(
            &mut |f, tri| faces.push((f, tri)),
            &b,
            front,
            span,
            true,
            false,
        )
        .unwrap();
        assert_eq!(h.storeys, 2);
        assert!((h.upper_floor - h.height - 0.16).abs() < 0.001);
        assert!(h.upper_height >= 2.58);
        let from = h.point(h.door, 1., 1.);
        let to = h.point(h.door, 1., h.upper_floor + 1.);
        assert!(!faces.iter().any(|(_, face)| crosses(from, to, *face)));
        let bay = h
            .bays
            .iter()
            .find(|v| v.face == 0 && v.sill > h.upper_floor)
            .unwrap();
        let eye = |depth| h.point(bay.x + 0.12, depth, bay.sill + bay.height / 3.);
        let hits: Vec<_> = faces
            .iter()
            .filter(|(_, tri)| crosses(eye(-1.), eye(0.35), *tri))
            .collect();
        assert_eq!(hits.len(), 1);
        assert!(matches!(hits[0].0,Finish::Pane([_,_,_,a]) if a>0.1&&a<0.4));
        assert!(faces.iter().any(|(f, _)| matches!(f, Finish::Curtain(_))));
        assert!(!faces.iter().any(|(f, _)| matches!(f, Finish::Glass)));
    }

    #[test]
    fn old_frames_default_to_a_single_storey() {
        let mut b = fixture();
        b.height = 8.8;
        let mut mesh = Mesh::default();
        building(&mut mesh, &b, true);
        let mut value = serde_json::to_value(&mesh.houses[0]).unwrap();
        for key in ["storeys", "upperFloor", "upperHeight", "bays"] {
            value.as_object_mut().unwrap().remove(key);
        }
        let h: House = serde_json::from_value(value).unwrap();
        assert_eq!(h.storeys, 1);
        assert!(h.bays.is_empty());
        let bytes = mesh.glb();
        let size = u32::from_le_bytes(bytes[12..16].try_into().unwrap()) as usize;
        let glb: serde_json::Value = serde_json::from_slice(&bytes[20..20 + size]).unwrap();
        let pane = glb["materials"]
            .as_array()
            .unwrap()
            .iter()
            .find(|v| v["name"] == "Window glass")
            .unwrap();
        assert_eq!(pane["alphaMode"], "BLEND");
        assert_eq!(pane["doubleSided"], true);
        assert_eq!(pane["extras"]["castsShadow"], false);
    }

    #[test]
    fn detailed_glb_records_only_accessible_ground_floors() {
        let mut b = fixture();
        let export = |b: &Building, near| {
            let mut mesh = Mesh::default();
            building(&mut mesh, b, near);
            let bytes = mesh.glb();
            let size = u32::from_le_bytes(bytes[12..16].try_into().unwrap()) as usize;
            serde_json::from_slice::<serde_json::Value>(&bytes[20..20 + size]).unwrap()
        };
        let glb = export(&b, true);
        let home: House = serde_json::from_value(glb["extras"]["houses"][0].clone()).unwrap();
        assert_eq!(home.along, [1., 0.]);
        let tree = |x, y| [x, y, 187., 2., 9.];
        let mut trees = vec![
            tree(1., 1.),
            tree(home.door, -4.),
            tree(home.window, -3.),
            tree(home.door, home.depth + 2.),
            tree(-2., 4.),
            tree(-10., 2.),
        ];
        House::clear_crowns(std::slice::from_ref(&home), &mut trees);
        assert_eq!(trees.len(), 2);
        assert!((trees[0][3] - 1.6).abs() < 1e-5);
        assert_eq!(trees[1][3], 2.);
        assert_eq!(home.point(home.door, 0., 0.)[2], home.origin[2]);
        assert!(export(&b, false).get("extras").is_none());
        b.height = 2.5;
        assert!(export(&b, true).get("extras").is_none());
    }
}
