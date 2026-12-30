//! Bind the fleet sections, trim schedule and rolling links to reusable glTF meshes.
use super::{BLACK, Lot, Model, Shape, Surface, TRIM, push, section};
use crate::rules::{
    fleet_body, fleet_fender, fleet_fitting, fleet_paint, fleet_parts, fleet_wheel,
};
use glam::{Vec3, vec3};
use serde_json::{Value, json};

impl Surface {
    fn roof(&mut self, color: [f32; 3], upper: &[Vec3; 8]) {
        for i in 1..7 {
            self.tri(color, upper[0], upper[i], upper[i + 1]);
        }
    }

    pub(super) fn absorb(&mut self, part: Self) {
        if let Some((lo, hi)) = part.bounds {
            let (min, max) = self.bounds.get_or_insert((lo, hi));
            *min = min.min(lo);
            *max = max.max(hi);
            self.vertices.extend(part.vertices);
        }
    }
}

fn parts() -> &'static [[f64; 15]] {
    let [count] = fleet_parts::evaluate([]);
    let base = fleet_parts::model::p_slot("parts").expect("VehicleFleet.Parts");
    fleet_parts::model::DEFAULT_P[base..base + 15 * count as usize]
        .as_chunks()
        .0
}

impl Model {
    pub(super) fn coachwork(&mut self, shape: Shape, level: u8) {
        let style = shape as u8 as f64;
        let profile = |index: f64| {
            let [w, y, nose, tail, corner, shade, panes] =
                fleet_body::evaluate([style, level.into(), index]).map(|v| v as f32);
            (
                section(w, y, nose, tail, corner),
                [shade; 3],
                panes as usize,
            )
        };
        let mut low = profile(0.).0;
        for step in 1..8 {
            let (high, tint, panes) = profile(step as f64);
            if step == 5 {
                low = high;
                continue;
            }
            if level == 2 && (step == 1 || step == 3 || step == 7) {
                continue;
            }
            let (surface, color) = if step == 1 {
                (&mut self.detail, BLACK)
            } else {
                (&mut self.paint, tint)
            };
            for i in 0..8 {
                let j = (i + 1) % 8;
                surface.quad(color, [low[i], low[j], high[j], high[i]]);
            }
            if step == 4 || step == 7 || (level == 2 && step == 6) {
                surface.roof(color, &high);
            }
            if step == 6 {
                self.windows(low, high, panes);
            }
            low = high;
        }
        for side in [-1., 1.] {
            for end in [-1., 1.] {
                self.fender(shape, level, side, end);
            }
        }
        for &row in parts() {
            for side in [-1., 1.] {
                self.fitting(style, level, side, row);
            }
        }
    }

    fn fitting(&mut self, style: f64, level: u8, side: f64, row: [f64; 15]) {
        let mut p = [0.; 15];
        p[..3].copy_from_slice(&[style, level.into(), side]);
        p[3..].copy_from_slice(&row[..12]);
        let [finish, x, y, z, w, h, d] = fleet_fitting::evaluate(p).map(|v| v as f32);
        let layer = match finish as u8 {
            1 => &mut self.paint,
            2 => &mut self.detail,
            3 => &mut self.lights,
            4 => &mut self.tail,
            _ => return,
        };
        let color = [row[12], row[13], row[14]].map(|v| v as f32);
        if level == 2 && finish >= 3. {
            let sign = z.signum();
            let p = vec3(x, y, z + sign * d / 2.);
            let u = Vec3::X * (w * sign / 2.);
            let v = Vec3::Y * (h / 2.);
            layer.quad(color, [p - u - v, p + u - v, p + u + v, p - u + v]);
        } else {
            layer.block(color, vec3(x, y, z), vec3(w, h, d));
        }
    }

    fn fender(&mut self, shape: Shape, level: u8, side: f32, end: f32) {
        let p = hub(shape, level, side, end).with_x(0.);
        let point = |i: usize| {
            let [steps, a, b, c, d, e, f] =
                fleet_fender::evaluate([shape as u8 as f64, level.into(), side.into(), i as f64])
                    .map(|v| v as f32);
            (steps as usize, p + vec3(a, b, c), p + vec3(d, e, f))
        };
        let (steps, mut a, mut b) = point(0);
        for i in 1..=steps {
            let (_, next_a, next_b) = point(i);
            self.detail
                .quad([0.041, 0.045, 0.049], [a, b, next_b, next_a]);
            (a, b) = (next_a, next_b);
        }
    }

    pub(super) fn stationary_wheels(&mut self, shape: Shape, level: u8) {
        for side in [-1., 1.] {
            for end in [-1., 1.] {
                let center = hub(shape, level, side, end);
                tyre(&mut self.detail, shape, level, side, center);
            }
        }
    }
}

fn hub(shape: Shape, level: u8, side: f32, end: f32) -> Vec3 {
    let [_, x, y, ..] = fleet_wheel::evaluate([shape as u8 as f64, level.into(), side.into(), 0.]);
    vec3(x as f32, y as f32, end * shape.size().axle)
}

fn tyre(mesh: &mut Surface, shape: Shape, level: u8, side: f32, center: Vec3) {
    let wheel = |i: usize| {
        fleet_wheel::evaluate([shape as u8 as f64, level.into(), side.into(), i as f64])
            .map(|v| v as f32)
    };
    let [n, _, _, _, _, _, tread, ..] = wheel(0);
    let facing = Vec3::X * side;
    let rim = center + facing * 0.012;
    for i in 0..n as usize {
        let [_, _, _, _, ay, az, _, spoke, _] = wheel(i);
        let [_, _, _, _, by, bz, ..] = wheel(i + 1);
        let (a, b) = (vec3(0., ay, az), vec3(0., by, bz));
        let back = center - Vec3::X * tread;
        if level < 2 {
            mesh.quad(BLACK, [back + a, back + b, center + b, center + a]);
        }
        mesh.tri(BLACK, center, center + a, center + b);
        let alloy = if spoke > 0. { [0.52, 0.55, 0.58] } else { TRIM };
        mesh.tri(alloy, rim, rim + a * 0.64, rim + b * 0.64);
        if level == 0 {
            let lip = rim + facing * 0.006;
            mesh.quad(
                [0.44, 0.46, 0.48],
                [
                    lip + a * 0.61,
                    lip + a * 0.67,
                    lip + b * 0.67,
                    lip + b * 0.61,
                ],
            );
            mesh.tri([0.21, 0.22, 0.24], lip, lip + a * 0.19, lip + b * 0.19);
        }
    }
}

impl Lot {
    fn actor(&mut self, shape: Shape, level: u8, paint: usize) -> Vec<Value> {
        let mut model = Model::default();
        model.coachwork(shape, level);
        let size = shape.size();
        model.contact.shadow(size.width, size.length);
        let style = shape as u8;
        let mut parts = Vec::new();
        for (surface, material) in [
            (model.paint, paint),
            (model.glazing, 1),
            (model.detail, 2),
            (model.contact, 3),
            (model.lights, 4),
            (model.tail, 5),
        ] {
            if !surface.vertices.is_empty() {
                parts.push(json!({"mesh":self.mesh(surface,material)}));
            }
        }
        for (slot, side) in [-1., 1.].into_iter().enumerate() {
            let mut surface = Surface::default();
            tyre(&mut surface, shape, level, side, Vec3::ZERO);
            let mesh = self.mesh(surface, 2);
            for (end_index, end) in [-1., 1.].into_iter().enumerate() {
                let center = hub(shape, level, side, end);
                parts.push(
                    json!({"mesh":mesh,"name":format!("Wheel{style}{level}{}",slot*2+end_index),
                    "translation":center.to_array()}),
                );
            }
        }
        parts
    }

    fn actor_root(&mut self, name: &str, parts: &[Value], standalone: bool) -> usize {
        let mut children = Vec::new();
        for mut part in parts.iter().cloned() {
            if standalone && let Some(tag) = part["name"].as_str() {
                part["name"] = json!(format!("{tag}Solo"));
            }
            children.push(push(&mut self.doc, "nodes", part));
        }
        push(
            &mut self.doc,
            "nodes",
            json!({"name":name,"children":children}),
        )
    }
}

pub(super) fn moving() -> Lot {
    let mut lot = Lot::new();
    let root = lot.doc.as_object_mut().expect("scene object");
    root.remove("extensionsUsed");
    root.remove("extensionsRequired");
    let mut light = lot.doc["materials"][2].clone();
    light["name"] = json!("Running lights");
    light["emissiveFactor"] = json!([1., 0.88, 0.65]);
    push(&mut lot.doc, "materials", light);
    let mut tail = lot.doc["materials"][2].clone();
    tail["name"] = json!("Tail lights");
    tail["emissiveFactor"] = json!([0.78, 0.012, 0.004]);
    push(&mut lot.doc, "materials", tail);
    for shape in [Shape::Sedan, Shape::Crossover, Shape::Pickup] {
        let style = shape as u8;
        let [r, g, b] = fleet_paint::evaluate([style.into()]);
        let mut enamel = lot.doc["materials"][0].clone();
        enamel["pbrMetallicRoughness"]["baseColorFactor"] = json!([r, g, b, 1.]);
        let paint = push(&mut lot.doc, "materials", enamel);
        for level in 0..3 {
            let parts = lot.actor(shape, level, paint);
            let name = format!("Car{style}{level}");
            // glTF scene roots must remain independently attachable in object-based loaders.
            let group = lot.actor_root(&name, &parts, false);
            push(&mut lot.doc["scenes"][0], "nodes", json!(group));
            let direct = lot.actor_root(&format!("{name}Solo"), &parts, true);
            push(
                &mut lot.doc,
                "scenes",
                json!({"name":name,"nodes":[direct]}),
            );
        }
    }
    lot
}
