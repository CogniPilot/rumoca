//! Static, instanced vehicles at detected parking positions. The local nose is
//! -Z and the wheel contact plane is Y=0. These shapes have no physics role.
use super::{
    glb::{encode, push, view},
    surface::Grid,
    vehicles::Vehicle,
};
use crate::rules::{bus_body, vehicle_appearance, vehicle_chassis};
use anyhow::{Result, ensure};
use glam::{Mat3, Quat, Vec3, vec3};
use serde_json::{Value, json};
use std::{collections::BTreeMap, f32::consts::TAU, fs, path::Path};

mod fleet;

type Rgb = [f32; 3];
const BLACK: Rgb = [0.019, 0.021, 0.025];
const TRIM: Rgb = [0.12, 0.135, 0.145];
const LIGHT: Rgb = [0.83, 0.86, 0.87];
const RED: Rgb = [0.74, 0.018, 0.009];
const GLASS: Rgb = [0.048, 0.092, 0.136];

#[derive(Default)]
struct Surface {
    vertices: Vec<u8>,
    bounds: Option<(Vec3, Vec3)>,
}

impl Surface {
    fn vertex(&mut self, p: Vec3, n: Vec3, color: Rgb, alpha: u8) {
        let (lo, hi) = self.bounds.get_or_insert((p, p));
        *lo = lo.min(p);
        *hi = hi.max(p);
        for v in [p, n] {
            self.vertices
                .extend(v.to_array().into_iter().flat_map(f32::to_le_bytes));
        }
        self.vertices
            .extend(color.map(|v| (v * 255.).round() as u8));
        self.vertices.push(alpha);
    }

    fn tri(&mut self, color: Rgb, a: Vec3, b: Vec3, c: Vec3) {
        let Some(n) = (b - a).cross(c - a).try_normalize() else {
            return;
        };
        for p in [a, b, c] {
            self.vertex(p, n, color, 255);
        }
    }

    fn quad(&mut self, color: Rgb, [a, b, c, d]: [Vec3; 4]) {
        self.tri(color, a, b, c);
        self.tri(color, a, c, d);
    }

    fn block(&mut self, color: Rgb, center: Vec3, size: Vec3) {
        let [x, y, z] = [Vec3::X, Vec3::Y, Vec3::Z].map(|v| v * size * 0.5);
        for (normal, a, b) in [(x, y, z), (y, z, x), (z, x, y)] {
            for side in [-1., 1.] {
                let p = center + normal * side;
                let u = a * side;
                self.quad(color, [p - u - b, p + u - b, p + u + b, p - u + b]);
            }
        }
    }

    fn shell(&mut self, color: Rgb, low: [Vec3; 8], high: [Vec3; 8]) {
        for i in 0..8 {
            let j = (i + 1) % 8;
            self.quad(color, [low[i], low[j], high[j], high[i]]);
        }
        for i in 1..7 {
            self.tri(color, high[0], high[i], high[i + 1]);
        }
    }

    // Fade to transparent just outside the sill, rather than painting a
    // rectangular shadow onto the aerial image or the underlying mesh.
    fn shadow(&mut self, width: f32, len: f32) {
        let core = vec3(0., 0.028, 0.);
        let point = |i: usize| {
            let (s, c) = (i as f32 * TAU / 16.).sin_cos();
            let round = |n: f32| n.signum() * n.abs().sqrt();
            vec3(round(c) * width, 0., -round(s) * len)
        };
        for i in 0..16 {
            let (a, b) = (point(i), point(i + 1));
            for (p, alpha) in [
                (Vec3::ZERO, 195),
                (a * 0.78, 175),
                (b * 0.78, 175),
                (a * 0.78, 175),
                (a * 1.14, 0),
                (b * 1.14, 0),
                (a * 0.78, 175),
                (b * 1.14, 0),
                (b * 0.78, 175),
            ] {
                self.vertex(core + p, Vec3::Y, [0.; 3], alpha);
            }
        }
    }
}

// Chamfered horizontal section, ordered around the roof.
fn section(w: f32, y: f32, front: f32, rear: f32, r: f32) -> [Vec3; 8] {
    [
        [r - w, rear],
        [w - r, rear],
        [w, rear - r],
        [w, front + r],
        [w - r, front],
        [r - w, front],
        [-w, front + r],
        [-w, rear - r],
    ]
    .map(|[x, z]| vec3(x, y, z))
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[repr(u8)]
enum Shape {
    Sedan,
    Crossover,
    Pickup,
    Compact,
    Bus,
}

#[derive(Clone, Copy)]
struct Size {
    width: f32,
    length: f32,
    axle: f32,
    wheel: f32,
}

impl Shape {
    fn size(self) -> Size {
        let [width, length, axle, wheel] =
            crate::rules::fleet_gear::evaluate([self as u8 as f64]).map(|v| v as f32);
        Size {
            width,
            length,
            axle,
            wheel,
        }
    }
}

#[derive(Default)]
struct Model {
    paint: Surface,
    glazing: Surface,
    detail: Surface,
    contact: Surface,
    lights: Surface,
    tail: Surface,
}

impl Model {
    fn build(shape: Shape, level: u8) -> Self {
        let mut model = Self::default();
        let size = shape.size();
        if shape == Shape::Bus {
            model.bus(size);
            for (side, end) in [(-1., -1.), (-1., 1.), (1., -1.), (1., 1.)] {
                model.wheel(size, side, end);
            }
        } else {
            model.coachwork(shape, level);
            model.stationary_wheels(shape, level);
        }
        model.contact.shadow(size.width, size.length);
        model
    }

    fn wheel(&mut self, size: Size, side: f32, end: f32) {
        let r = size.wheel;
        let center = vec3((size.width + 0.018) * side, r - 0.012, size.axle * end);
        let face = Vec3::X * side;
        let point = |i: usize| {
            let (s, c) = (side * i as f32 * TAU / 12.).sin_cos();
            vec3(0., r * c, r * s)
        };
        let hub = center + face * 0.015;
        for i in 0..12 {
            let (a, b) = (point(i), point(i + 1));
            let recess = center - face * (0.63 * r);
            self.detail
                .quad(BLACK, [recess + a, recess + b, center + b, center + a]);
            self.detail.tri(BLACK, center, center + a, center + b);
            let spoke = if i % 2 == 0 { [0.48, 0.49, 0.5] } else { TRIM };
            self.detail.tri(spoke, hub, hub + a * 0.62, hub + b * 0.62);
        }
    }

    fn windows(&mut self, low: [Vec3; 8], high: [Vec3; 8], panes: usize) {
        for i in [0, 2, 4, 6] {
            let count = if i % 4 == 0 { 1 } else { panes };
            let a = low[i];
            let normal = (low[i + 1] - a).cross(high[i] - a).normalize();
            let at = |f: f32, h: f32| {
                low[i]
                    .lerp(low[i + 1], f)
                    .lerp(high[i].lerp(high[i + 1], f), h)
                    + normal * 0.012
            };
            for n in 0..count {
                let from = (n as f32 + 0.043) / count as f32;
                let to = (n as f32 + 0.957) / count as f32;
                self.glazing.quad(
                    GLASS,
                    [at(from, 0.055), at(to, 0.055), at(to, 0.95), at(from, 0.95)],
                );
            }
        }
    }

    fn bus(&mut self, size: Size) {
        let w = size.width;
        let [
            l,
            frame_width,
            frame_length,
            frame_y,
            frame_height,
            width,
            depth,
            y,
            height,
            z,
        ] = bus_body::evaluate([w.into(), size.length.into()]).map(|v| v as f32);
        let cab = -l + 1.54;
        self.detail.block(
            BLACK,
            vec3(0., frame_y, 0.),
            vec3(frame_width, frame_height, frame_length),
        );
        for end in [-z, z] {
            self.detail
                .block(BLACK, vec3(0., y, end), vec3(width, height, depth));
        }
        let sides = section(w, 1.7, cab, l, 0.09);
        let header = section(w - 0.022, 2.79, cab + 0.12, l - 0.015, 0.10);
        self.paint
            .shell([1.; 3], section(w, 0.57, cab, l, 0.09), sides);
        self.paint.shell([1.; 3], sides, header);
        self.windows(sides, header, 10);
        let roof = section(w - 0.04, 3.005, cab + 0.13, l - 0.025, 0.1);
        self.paint.shell([1.; 3], header, roof);
        self.detail.shell(
            LIGHT,
            roof,
            section(w - 0.32, 3.19, cab + 0.29, l - 0.20, 0.11),
        );
        self.paint.shell(
            [1.; 3],
            section(w, 0.48, -l, cab + 0.17, 0.18),
            section(w - 0.16, 1.42, -l + 0.18, cab + 0.22, 0.18),
        );
        self.detail
            .block(BLACK, vec3(0., 0.95, -l + 0.053), vec3(1.12, 0.63, 0.14));
        for side in [-1., 1.] {
            for h in [0.85, 1.19, 1.61] {
                self.detail.block(
                    BLACK,
                    vec3(w * side, h, 0.78),
                    vec3(0.045, 0.086, 2. * l - 1.7),
                );
            }
            self.detail.block(
                LIGHT,
                vec3(0.79 * side, 1.01, -l + 0.066),
                vec3(0.34, 0.21, 0.16),
            );
            self.detail
                .block(RED, vec3(0.83 * side, 1.25, l), vec3(0.19, 0.32, 0.08));
            self.detail.block(
                BLACK,
                vec3(w * side, 1.94, cab + 0.09),
                vec3(0.4, 0.08, 0.08),
            );
            self.detail.block(
                TRIM,
                vec3((w + 0.23) * side, 1.98, cab + 0.09),
                vec3(0.14, 0.35, 0.1),
            );
            for z in [cab + 0.1, l - 0.015] {
                self.detail
                    .block(RED, vec3(side * 0.83, 2.9, z), vec3(0.28, 0.13, 0.12));
            }
        }
    }
}

#[derive(Default)]
struct Instances {
    centers: Vec<[f32; 3]>,
    rotations: Vec<[f32; 4]>,
    scales: Vec<[f32; 3]>,
    paints: Vec<[f32; 3]>,
}

// Fit the chassis plane to the four contact samples, preserving heading in
// map space. The small tyre overlap handles slight non-planarity.
fn chassis(v: &Vehicle, shape: Shape, at: impl Fn(f32, f32) -> f32) -> (Vec3, Quat, Vec3) {
    let size = shape.size();
    let scale = vec3(1., 1., v.length / (2. * size.length));
    let (s, c) = v.yaw.sin_cos();
    let x = vec3(c, 0., s);
    let z = vec3(-s, 0., c);
    let track = size.width - 0.08;
    let axle = size.axle * scale.z;
    let sample = |side: f32, end: f32| {
        let offset = x * (track * side) + z * (axle * end);
        at(v.x + offset.x, v.z + offset.z)
    };
    let [lf, rf, lr, rr] = [
        sample(-1., -1.),
        sample(1., -1.),
        sample(-1., 1.),
        sample(1., 1.),
    ];
    let [across, along, height] = vehicle_chassis::evaluate(
        [
            track,
            axle,
            lf,
            rf,
            lr,
            rr,
            f32::from(v.curb),
            super::streets::dimensions().pavement_height,
        ]
        .map(f64::from),
    )
    .map(|v| v as f32);
    let back = (z + Vec3::Y * along).normalize();
    let up = back.cross(x + Vec3::Y * across).normalize();
    let basis = Mat3::from_cols(up.cross(back), up, back);
    let center = vec3(v.x, height, v.z);
    (center, Quat::from_mat3(&basis).normalize(), scale)
}

type Cell = (i32, i32, Shape);
fn group(cars: &[Vehicle], grid: &Grid) -> Result<BTreeMap<Cell, Instances>> {
    let mut groups = BTreeMap::<Cell, Instances>::new();
    for v in cars {
        ensure!(
            [v.x, v.z, v.yaw, v.length, v.confidence]
                .into_iter()
                .chain(v.color)
                .all(f32::is_finite)
                && v.length > 0.,
            "Invalid parked vehicle"
        );
        let seed = v.x.to_bits().wrapping_mul(0x907d_bf25) ^ v.z.to_bits().rotate_left(9);
        let [r, g, b] = v.color.map(f64::from);
        let [variant, red, green, blue] =
            vehicle_appearance::evaluate([v.bus.into(), (seed >> 29).into(), r, g, b]);
        let shape = [
            Shape::Sedan,
            Shape::Crossover,
            Shape::Pickup,
            Shape::Compact,
            Shape::Bus,
        ][variant as usize];
        let (p, q, scale) = chassis(v, shape, |x, z| grid.at(x, z));
        ensure!(
            p.is_finite() && q.is_finite(),
            "No ground under parked vehicle"
        );
        let cell = |s: f32| (s / 650.).floor() as i32;
        let row = groups.entry((cell(p.x), cell(p.z), shape)).or_default();
        row.centers.push(p.to_array());
        row.rotations.push(q.to_array());
        row.scales.push(scale.to_array());
        row.paints.push([red, green, blue].map(|v| v as f32));
    }
    Ok(groups)
}

struct Lot {
    doc: Value,
    bin: Vec<u8>,
}
impl Lot {
    fn new() -> Self {
        let pbr = |name: &str, rough: f32, metal: f32| json!({"name":name,"pbrMetallicRoughness":{"metallicFactor":metal,"roughnessFactor":rough}});
        let mut shadow = pbr("Contact", 1., 0.);
        shadow["alphaMode"] = json!("BLEND");
        let doc = json!({
            "asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[]}],
            "extensionsUsed":["EXT_mesh_gpu_instancing"],"extensionsRequired":["EXT_mesh_gpu_instancing"],
            "materials":[pbr("Enamel",0.28,0.26),pbr("Smoked glass",0.15,0.62),pbr("Vehicle trim",0.63,0.08),shadow]
        });
        Self {
            doc,
            bin: Vec::new(),
        }
    }
    fn attribute<const N: usize>(&mut self, rows: &[[f32; N]]) -> usize {
        let data: Vec<u8> = rows
            .iter()
            .flatten()
            .flat_map(|v| v.to_le_bytes())
            .collect();
        let vb = view(&mut self.doc, &mut self.bin, &data, json!({}));
        push(
            &mut self.doc,
            "accessors",
            json!({"bufferView":vb,"componentType":5126,"count":rows.len(),"type":format!("VEC{N}")}),
        )
    }
    fn mesh(&mut self, surface: Surface, material: usize) -> usize {
        let (min, max) = surface.bounds.expect("vehicle part geometry");
        let count = surface.vertices.len() / 28;
        let vb = view(
            &mut self.doc,
            &mut self.bin,
            &surface.vertices,
            json!({"target":34962,"byteStride":28}),
        );
        let mut attr = json!({});
        for (name, offset) in [("POSITION", 0), ("NORMAL", 12), ("COLOR_0", 24)] {
            let mut row = json!({"bufferView":vb,"byteOffset":offset,"componentType":5126,"count":count,"type":"VEC3"});
            if name == "POSITION" {
                row["min"] = json!(min.to_array());
                row["max"] = json!(max.to_array());
            }
            if name == "COLOR_0" {
                row["type"] = json!("VEC4");
                row["normalized"] = json!(true);
                row["componentType"] = json!(5121);
            }
            attr[name] = json!(push(&mut self.doc, "accessors", row));
        }
        push(
            &mut self.doc,
            "meshes",
            json!({"primitives":[{"attributes":attr,"material":material}]}),
        )
    }
    fn model(&mut self, shape: Shape, level: u8) -> [usize; 4] {
        let mut model = Model::build(shape, level);
        let first = if shape == Shape::Bus {
            0
        } else {
            4 + level as usize * 4
        };
        model.detail.absorb(model.lights);
        model.detail.absorb(model.tail);
        [
            self.mesh(model.paint, first),
            self.mesh(model.glazing, first + 1),
            self.mesh(model.detail, first + 2),
            self.mesh(model.contact, first + 3),
        ]
    }
    fn place(&mut self, cell: Cell, parts: &[[usize; 4]], group: Instances) {
        let attrs = json!({
            "TRANSLATION":self.attribute(&group.centers),
            "ROTATION":self.attribute(&group.rotations),
            "SCALE":self.attribute(&group.scales)
        });
        // Only the enamel takes the detected paint colour. The other parts
        // share the same transform accessors without tinting lights or glass.
        let paint = self.attribute(&group.paints);
        for (i, mesh) in parts.iter().flatten().enumerate() {
            let mut attrs = attrs.clone();
            if i % 4 == 0 {
                attrs["_COLOR_0"] = json!(paint);
            }
            let node = push(
                &mut self.doc,
                "nodes",
                json!({
                    "name":format!("Parked {:?} {} {} {i}",cell.2,cell.0,cell.1),
                    "mesh":mesh,"extensions":{"EXT_mesh_gpu_instancing":{"attributes":attrs}}
                }),
            );
            push(&mut self.doc["scenes"][0], "nodes", json!(node));
        }
    }
}

/// Survey actors and the parked fleet share vehicle geometry.
pub(crate) fn fleet_bytes() -> Result<Vec<u8>> {
    let mut lot = fleet::moving();
    encode(&mut lot.doc, &lot.bin)
}

pub(super) fn vehicle(path: &Path) -> Result<()> {
    fs::write(path, fleet_bytes()?)?;
    Ok(())
}

pub(super) fn export(vehicles: &[Vehicle], grid: &Grid, path: &Path) -> Result<()> {
    if vehicles.is_empty() {
        let mut empty = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{}]});
        fs::write(path, encode(&mut empty, &[])?)?;
        return Ok(());
    }
    let mut lot = Lot::new();
    for level in 0..3 {
        for i in 0..4 {
            let mut material = lot.doc["materials"][i].clone();
            material["extras"] =
                json!({"carDetail":level,"castsShadow":i!=3,"receivesShadow":true});
            push(&mut lot.doc, "materials", material);
        }
    }
    let mut models = BTreeMap::new();
    for (key, group) in group(vehicles, grid)? {
        let model = models.entry(key.2).or_insert_with(|| {
            let count = if key.2 == Shape::Bus { 1 } else { 3 };
            (0..count)
                .map(|level| lot.model(key.2, level))
                .collect::<Vec<_>>()
        });
        lot.place(key, model, group);
    }
    fs::write(path, encode(&mut lot.doc, &lot.bin)?)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nine_drivable_variants_share_meshes_with_the_native_scenes() {
        let doc = fleet::moving().doc;
        let library = doc["scenes"][0]["nodes"].as_array().unwrap();
        assert_eq!(library.len(), 9);
        let node = |id: &Value| &doc["nodes"][id.as_u64().unwrap() as usize];
        let mesh_ids = |root: &Value| {
            root["children"]
                .as_array()
                .unwrap()
                .iter()
                .map(|id| node(id)["mesh"].as_u64().unwrap() as usize)
                .collect::<Vec<_>>()
        };
        let mut previous = 0;
        for (index, id) in library.iter().enumerate() {
            let (style, level) = (index / 3, index % 3);
            let group = node(id);
            assert_eq!(group["name"], format!("Car{style}{level}"));
            let native = node(&doc["scenes"][index + 1]["nodes"][0]);
            let meshes = mesh_ids(group);
            assert_eq!(mesh_ids(native), meshes);
            let links = group["children"].as_array().unwrap();
            let wheels = links.iter().map(node).filter(|n| {
                n["name"]
                    .as_str()
                    .is_some_and(|name| name.starts_with("Wheel"))
            });
            assert_eq!(wheels.count(), 4);
            let vertices = meshes
                .iter()
                .map(|&i| {
                    let pos = doc["meshes"][i]["primitives"][0]["attributes"]["POSITION"]
                        .as_u64()
                        .unwrap();
                    doc["accessors"][pos as usize]["count"].as_u64().unwrap()
                })
                .sum::<u64>();
            assert!(level == 0 || vertices < previous);
            previous = vertices;
        }
    }

    #[test]
    fn all_shapes_have_valid_wheels_windows_and_shadows() {
        for shape in [
            Shape::Sedan,
            Shape::Compact,
            Shape::Crossover,
            Shape::Pickup,
            Shape::Bus,
        ] {
            let m = Model::build(shape, 0);
            let (low, high) = m.detail.bounds.unwrap();
            assert!((low.y + 0.012).abs() < 0.001);
            assert!(high.y > 0.7);
            assert!(m.glazing.bounds.unwrap().0.y > 0.7);
            assert!(m.contact.bounds.unwrap().1.y < 0.04);
            for part in [&m.paint, &m.glazing, &m.detail, &m.contact] {
                assert!(!part.vertices.is_empty());
                assert!(part.vertices.len().is_multiple_of(3 * 28));
            }
        }
    }

    #[test]
    fn bus_impact_bars_project_beyond_the_body_and_hide_the_frame() {
        let size = Shape::Bus.size();
        let bus = Model::build(Shape::Bus, 0);
        let (front, rear) = bus.paint.bounds.unwrap();
        let (nose, tail) = bus.detail.bounds.unwrap();
        assert!((nose.z + size.length).abs() < 1e-5 && (tail.z - size.length).abs() < 1e-5);
        assert!(front.z - nose.z > 0.1 && tail.z - rear.z > 0.1);
        // No black chassis triangle may share the painted rear face.
        for tri in bus.detail.vertices.as_chunks::<84>().0 {
            let coplanar = tri.as_chunks::<28>().0.iter().all(|vertex| {
                let z = f32::from_le_bytes(vertex[8..12].try_into().unwrap());
                (z - rear.z).abs() < 0.001
            });
            assert!(!coplanar);
        }
    }

    #[test]
    fn only_the_body_receives_paint_and_all_parts_share_transforms() {
        let mut lot = Lot::new();
        let parts = lot.model(Shape::Bus, 0);
        let group = Instances {
            centers: vec![[3., 214., -5.], [9., 214., -5.]],
            rotations: vec![[0., 0., 0., 1.]; 2],
            scales: vec![[1.; 3]; 2],
            paints: vec![[1., 0.405, 0.013]; 2],
        };
        lot.place((0, 0, Shape::Bus), &[parts], group);
        let nodes = lot.doc["nodes"].as_array().unwrap();
        assert_eq!(nodes.len(), 4);
        let attrs = |i: usize| &nodes[i]["extensions"]["EXT_mesh_gpu_instancing"]["attributes"];
        for (i, node) in nodes.iter().enumerate() {
            assert_eq!(attrs(i)["TRANSLATION"], attrs(0)["TRANSLATION"]);
            assert_eq!(attrs(i)["_COLOR_0"].is_number(), node["mesh"] == parts[0]);
        }
        assert_eq!(lot.doc["materials"][3]["alphaMode"], "BLEND");
    }

    #[test]
    fn vehicle_tracks_terrain_and_heading_at_each_axle() {
        let v = Vehicle {
            x: 3.,
            z: -8.,
            yaw: TAU / 4.,
            length: 4.56,
            bus: false,
            curb: false,
            color: [0.5; 3],
            confidence: 1.,
        };
        let ground = |x: f32, z: f32| 214. + 0.02 * x - 0.05 * z;
        let (p, q, _) = chassis(&v, Shape::Sedan, ground);
        assert!((q * Vec3::NEG_Z).x > 0.99);
        let (curb, _, _) = chassis(&Vehicle { curb: true, ..v }, Shape::Sedan, ground);
        assert!((curb.y - p.y - super::super::streets::dimensions().pavement_height).abs() < 1e-5);
        for x in [-0.83, 0.83] {
            for z in [-1.39, 1.39] {
                let at = p + q * vec3(x, 0., z);
                assert!((ground(at.x, at.z) - at.y).abs() < 0.001);
            }
        }
    }
}
