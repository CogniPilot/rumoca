//! Shared instanced furniture, lighting and collision from Modelica room plans.
use crate::{
    geometry::House,
    mesh::{push, view},
    rules,
    rules::{
        interior_bay,
        interior_catalog::{self, model},
        interior_decor, interior_floor, interior_network, interior_place, interior_stair,
        interior_texture, interior_training, interior_trim,
    },
};
use anyhow::{Result, ensure};
use glam::{Quat, Vec3};
use serde_json::{Value, json};
use std::{collections::BTreeMap, sync::LazyLock};
type Solid = [f32; 7];

#[derive(Default)]
struct Network([f64; 9]);

impl Network {
    fn evaluate(&self, inputs: [f64; 4]) -> [f64; 10] {
        let mut args = [0.; 13];
        args[..4].copy_from_slice(&inputs);
        args[4..].copy_from_slice(&self.0);
        interior_network::evaluate(args)
    }

    fn train() -> Self {
        let mut net = Self::default();
        let [samples, ..] = interior_training::evaluate([0.]);
        for i in 0..samples as usize {
            let [_, span, run, target, rate] = interior_training::evaluate([i as f64]);
            let result = net.evaluate([span, run, target, rate]);
            net.0.copy_from_slice(&result[1..]);
        }
        net
    }
}

// The compiler packs parameter arrays in row-major order. Resolve each base
// by symbol, independent of the order of other declarations in the model.
fn rows<const N: usize>(key: &str, count: f64) -> &'static [[f64; N]] {
    let start = model::p_slot(key).expect("Interiors.Catalog parameter");
    let table = &model::DEFAULT_P[start..start + N * count as usize];
    table.as_chunks().0
}

pub(crate) struct Catalog {
    network: Network,
    parts: &'static [[f64; 8]],
    finishes: &'static [[f64; 7]],
    maps: BTreeMap<usize, [Vec<u8>; 3]>,
}

impl Catalog {
    #[cfg(terrain_survey)]
    pub(crate) fn new() -> Self {
        Self::build(128)
    }

    fn live() -> &'static Self {
        static CATALOG: LazyLock<Catalog> = LazyLock::new(|| Catalog::build(64));
        &CATALOG
    }

    fn build(side: u32) -> Self {
        let [count, materials] = interior_catalog::evaluate([]);
        let finishes = rows::<7>("finishes", materials);
        let mut maps = BTreeMap::new();
        for [_, _, _, _, _, grain, _] in finishes {
            if *grain > 0. && !maps.contains_key(&(*grain as usize)) {
                maps.insert(*grain as usize, texture(*grain, side));
            }
        }
        Self {
            network: Network::train(),
            parts: rows("parts", count),
            finishes,
            maps,
        }
    }

    pub(super) fn layout(&self, house: &House, mut draw: impl FnMut(usize, [f32; 3], [f32; 3])) {
        for side in [1., -1.] {
            self.bay(house, 0., house.height, side, &mut draw);
        }
        if house.storeys < 2 {
            return;
        }
        for side in [1., -1.] {
            self.bay(
                house,
                house.upper_floor,
                house.upper_height,
                side,
                &mut draw,
            );
        }
        let stair = |i: usize| {
            interior_stair::evaluate([
                house.width.into(),
                house.depth.into(),
                house.thickness.into(),
                house.upper_floor.into(),
                house.upper_height.into(),
                i as f64,
            ])
            .map(|v| v as f32)
        };
        for i in 1..=stair(1)[0] as usize {
            let [_, x, y, z, w, d, h, id] = stair(i);
            draw(id as usize, [x, y, z], [w, d, h]);
        }
    }

    fn bay(
        &self,
        house: &House,
        base: f32,
        height: f32,
        side: f64,
        draw: &mut impl FnMut(usize, [f32; 3], [f32; 3]),
    ) {
        let level = f64::from(base > 0.);
        let wall = f64::from(house.thickness);
        let [span, run, origin] = interior_bay::evaluate([
            house.width.into(),
            house.depth.into(),
            wall,
            house.door.into(),
            house.door_width.into(),
            side,
            house.storeys as f64,
            level,
        ]);
        let score = self.network.evaluate([span, run, 0., 0.])[0];
        for &[kind, material, dx, dy, z, w, d, h] in self.parts {
            let [enabled, x, y, z, w, d, h] = interior_place::evaluate([
                span,
                run,
                height.into(),
                side,
                score,
                level,
                kind,
                dx,
                dy,
                z,
                w,
                d,
                h,
            ]);
            if enabled <= 0. {
                continue;
            }
            draw(
                material as usize,
                [origin + side * x, wall + y, f64::from(base) + z].map(|v| v as f32),
                [w, d, h].map(|v| v as f32),
            );
        }
    }

    #[cfg(terrain_survey)]
    pub(crate) fn scene(&self, houses: &[House]) -> Result<Vec<u8>> {
        let mut doc = json!({"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[]}]});
        let mut bytes = Vec::new();
        self.append(&mut doc, &mut bytes, houses)?;
        crate::mesh::encode(&mut doc, &bytes)
    }

    fn append(&self, doc: &mut Value, bin: &mut Vec<u8>, houses: &[House]) -> Result<()> {
        let mut lights = Vec::new();
        let mut batches = BTreeMap::<usize, Batch>::new();
        for house in houses {
            let [east, north] = house.along;
            let rotation = Quat::from_rotation_y(north.atan2(east)).to_array();
            let mut draw = |material, [x, y, z]: [f32; 3], [w, d, h]: [f32; 3]| {
                let [e, n, u] = house.point(x, y, z);
                let [finish, offset, radius, power, r, g, b] = interior_decor::evaluate(
                    [
                        house.origin[0],
                        house.origin[1],
                        x,
                        y,
                        z,
                        house.door,
                        material as f32,
                        w,
                    ]
                    .map(f64::from),
                )
                .map(|v| v as f32);
                lights.extend((power > 0.).then_some([e, n, u + offset, radius, power, r, g, b]));
                let batch = batches.entry(finish as usize).or_default();
                batch.positions.push([e, u, -n]);
                batch.rotations.push(rotation);
                batch.scales.push([w, h, d]);
            };
            self.layout(house, &mut draw);
            shell(house, draw);
        }
        ensure!(!batches.is_empty(), "No usable rooms in this tile");
        let mut file = File::new(doc, bin);
        let maps = self
            .maps
            .iter()
            .map(|(&key, set)| (key, set.each_ref().map(|bytes| file.image(bytes))))
            .collect::<BTreeMap<_, _>>();
        for (id, batch) in batches {
            let [r, g, b, rough, metal, grain, emit] = self.finishes[id - 1];
            let mut material = json!({"name":format!("Interior {id}"),"emissiveFactor":[r*emit,g*emit,b*emit],
                "pbrMetallicRoughness":{"baseColorFactor":[r,g,b,1],"metallicFactor":metal,"roughnessFactor":rough}});
            if let Some([color, normal, channels]) = maps.get(&(grain as usize)) {
                material["normalTexture"] = json!({"index":normal});
                material["pbrMetallicRoughness"]["baseColorTexture"] = json!({"index":color});
                material["pbrMetallicRoughness"]["metallicRoughnessTexture"] =
                    json!({"index":channels});
            }
            file.append(material, batch);
        }
        append_lights(file.doc, &lights);
        Ok(())
    }
}

fn shell(house: &House, mut draw: impl FnMut(usize, [f32; 3], [f32; 3])) {
    let floor = |i: usize, j: usize| {
        interior_floor::evaluate([
            house.width.into(),
            house.depth.into(),
            house.thickness.into(),
            i as f64,
            j as f64,
        ])
    };
    let [cols, rows, ..] = floor(0, 0);
    for j in 0..rows as usize {
        for i in 0..cols as usize {
            let [_, _, x, y, z, w, d, h, id] = floor(i, j).map(|v| v as f32);
            draw(id as usize, [x, y, z], [w, d, h]);
        }
    }
    for (side, front) in [(-1., 1.), (1., 1.), (-1., -1.), (1., -1.)] {
        let trim = |index: usize| {
            interior_trim::evaluate(
                [
                    house.width,
                    house.depth,
                    house.height,
                    house.thickness,
                    house.door,
                    house.door_width,
                    house.door_height,
                    house.window,
                    house.window_width,
                    house.window_height,
                    house.sill,
                    side,
                    front,
                    index as f32,
                ]
                .map(f64::from),
            )
        };
        for index in 1..=trim(1)[0] as usize {
            let [_, id, x, y, z, w, d, h] = trim(index).map(|v| v as f32);
            if id > 0. {
                draw(id as usize, [x, y, z], [w, d, h]);
            }
        }
    }
}

fn texture(grain: f64, side: u32) -> [Vec<u8>; 3] {
    let mut planes = [Vec::new(), Vec::new(), Vec::new()];
    for i in 0..side * side {
        let unit = |v: u32| (f64::from(v) + 0.5) / f64::from(side);
        let [red, green, blue, x, y, z, r] =
            interior_texture::evaluate([unit(i % side), unit(i / side), grain]);
        for (plane, values) in planes
            .iter_mut()
            .zip([[red, green, blue], [x, y, z], [1., r, 1.]])
        {
            plane.extend(values.map(|v| (v * 255.).round() as u8));
        }
    }
    planes.map(|plane| crate::materials::png(plane, side as usize))
}

#[derive(Default)]
struct Batch {
    positions: Vec<[f32; 3]>,
    rotations: Vec<[f32; 4]>,
    scales: Vec<[f32; 3]>,
}

struct File<'a> {
    doc: &'a mut Value,
    bin: &'a mut Vec<u8>,
    geometry: Value,
}

impl<'a> File<'a> {
    fn new(doc: &'a mut Value, bin: &'a mut Vec<u8>) -> Self {
        doc["extensionsUsed"] = json!(["EXT_mesh_gpu_instancing"]);
        doc["extensionsRequired"] = json!(["EXT_mesh_gpu_instancing"]);
        let mut file = Self {
            doc,
            bin,
            geometry: json!({}),
        };
        let mut positions = Vec::new();
        let mut normals = Vec::new();
        let mut tangents = Vec::new();
        let mut uv = Vec::new();
        let axes = [
            [Vec3::X, Vec3::Y, Vec3::Z],
            [Vec3::Y, Vec3::Z, Vec3::X],
            [Vec3::Z, Vec3::X, Vec3::Y],
        ];
        for ([n, u, v], side) in axes
            .into_iter()
            .flat_map(|axis| [-1., 1.].map(|side| (axis, side)))
        {
            let tangent = u * side;
            for [s, t] in [[0., 0.], [1., 0.], [1., 1.], [0., 0.], [1., 1.], [0., 1.]] {
                let p = n * side * 0.5 + tangent * (s - 0.5) + v * (t - 0.5);
                positions.push(p.to_array());
                normals.push((n * side).to_array());
                tangents.push(tangent.extend(-1.).to_array());
                uv.push([s, 1. - t]);
            }
        }
        file.geometry = json!({"POSITION":file.attribute(&positions),"NORMAL":file.attribute(&normals),
            "TEXCOORD_0":file.attribute(&uv),"TANGENT":file.attribute(&tangents)});
        file
    }

    fn image(&mut self, bytes: &[u8]) -> usize {
        let index = view(self.doc, self.bin, bytes, json!({}));
        let image = push(
            self.doc,
            "images",
            json!({"bufferView":index,"mimeType":"image/png"}),
        );
        push(self.doc, "textures", json!({"source":image}))
    }

    fn attribute<const N: usize>(&mut self, rows: &[[f32; N]]) -> usize {
        let bytes: Vec<u8> = rows
            .iter()
            .flatten()
            .copied()
            .flat_map(f32::to_le_bytes)
            .collect();
        let index = view(self.doc, self.bin, &bytes, json!({"target":34962}));
        let mut attr = json!({"bufferView":index,"type":format!("VEC{N}"),"componentType":5126,"count":rows.len()});
        if N == 3 {
            let axis = |f: fn(f32, f32) -> f32| {
                (0..N)
                    .map(|i| rows.iter().map(|row| row[i]).reduce(f).unwrap())
                    .collect::<Vec<_>>()
            };
            attr["min"] = json!(axis(f32::min));
            attr["max"] = json!(axis(f32::max));
        }
        push(self.doc, "accessors", attr)
    }

    fn append(&mut self, material: Value, batch: Batch) {
        let material = push(self.doc, "materials", material);
        let mesh = push(
            self.doc,
            "meshes",
            json!({"primitives":[{"attributes":self.geometry,"material":material}]}),
        );
        let attrs = json!({"TRANSLATION":self.attribute(&batch.positions),"ROTATION":self.attribute(&batch.rotations),"SCALE":self.attribute(&batch.scales)});
        let node = push(
            self.doc,
            "nodes",
            json!({"mesh":mesh,"extensions":{"EXT_mesh_gpu_instancing":{"attributes":attrs}}}),
        );
        push(&mut self.doc["scenes"][0], "nodes", json!(node));
    }
}

impl House {
    pub(crate) fn ceiling(&self) -> f32 {
        self.height.max(self.upper_floor + self.upper_height)
    }

    fn panel(&self, index: usize, roof: f32) -> [f32; 7] {
        rules::house_panel::evaluate(
            [
                self.width,
                self.depth,
                self.ceiling(),
                self.thickness,
                self.door,
                self.door_width,
                self.door_height,
                self.window,
                self.window_width,
                self.window_height,
                self.sill,
                index as f32,
                roof,
            ]
            .map(f64::from),
        )
        .map(|v| v as f32)
    }
    pub(crate) fn solids(&self, catalog: &Catalog, roof: f32, rows: &mut Vec<Solid>) {
        let yaw = self.along[1].atan2(self.along[0]);
        let mut push = |[x, y, z]: [f32; 3], [w, d, h]: [f32; 3]| {
            let [e, n, up] = self.point(x, y, z);
            rows.push([e, n, up, w / 2., d / 2., h / 2., yaw]);
        };
        for i in 1..=self.panel(1, roof)[0] as usize {
            let [_, x, y, z, w, d, h] = self.panel(i, roof);
            push([x, y, z], [w, d, h]);
        }
        catalog.layout(self, |_, center, size| {
            if rules::room_solid::evaluate(size.map(f64::from))[0] > 0. {
                push(center, size);
            }
        });
    }
}

fn append_lights(doc: &mut Value, lights: &[[f32; 8]]) {
    let extras = &mut doc["scenes"][0]["extras"];
    if extras.is_null() {
        *extras = json!({});
    }
    for light in lights {
        push(extras, "roomLights", json!(light));
    }
}

/// Replacement contacts and shelter boxes travel with the detailed mesh.
/// An older resident keeps its complete coarse contacts up to the LOD swap.
#[derive(Default)]
pub(crate) struct Scene {
    pub(crate) deck: crate::mesh::Batch,
    pub(crate) lamps: crate::mesh::Batch,
    pub(crate) proxy: Option<usize>,
    pub(crate) replaced: Vec<usize>,
    pub(crate) shelters: Vec<[f32; 8]>,
    pub(crate) boxes: Vec<Solid>,
    pub(crate) lights: Vec<[f32; 8]>,
}

impl Scene {
    pub(crate) fn house(&mut self, house: &House, top: f32) {
        let Some(index) = self.proxy else {
            return;
        };
        self.replaced.push(index);
        let [x, y, z] = house.origin;
        let [u, v] = house.along;
        self.shelters
            .push([x, y, z, u, v, house.width, house.depth, house.ceiling()]);
        house.solids(Catalog::live(), top - z, &mut self.boxes);
    }

    pub(crate) fn append(
        &self,
        doc: &mut Value,
        bin: &mut Vec<u8>,
        houses: &[House],
    ) -> Result<()> {
        if self.replaced.is_empty() {
            return Ok(());
        }
        self.deck.append(
            doc,
            bin,
            Some(crate::materials::Finish::Concrete),
            "Interior hangar slab",
            0.88,
        );
        let count = doc["materials"].as_array().map_or(0, Vec::len);
        self.lamps
            .append(doc, bin, None, "Interior hangar lights", 0.48);
        if let Some(lamp) = doc["materials"].get_mut(count) {
            lamp["emissiveFactor"] = json!([1.0, 0.92, 0.80]);
        }
        if !houses.is_empty() {
            Catalog::live().append(doc, bin, houses)?;
        }
        append_lights(doc, &self.lights);
        let extras = &mut doc["scenes"][0]["extras"];
        extras["interiorBoxes"] = json!(self.boxes);
        extras["shelters"] = json!(self.shelters);
        extras["replacedProxies"] = json!(self.replaced);
        Ok(())
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn synthetic_split_classifier_generalizes_to_unseen_footprints() {
        let net = Network::train();
        assert_eq!(net.0, Network::train().0);
        let samples = interior_training::evaluate([0.])[0] as usize;
        let mut correct = 0;
        for i in samples..samples + 500 {
            let [_, span, run, target, _] = interior_training::evaluate([i as f64]);
            let score = net.evaluate([span, run, 0., 0.])[0];
            correct += usize::from((score > 0.55) == (target > 0.5));
        }
        assert!(correct > 475, "{correct}/500 held-out synthetic rooms");
        assert!(net.evaluate([1., 12., 0., 0.])[0] < 0.1);
        assert!(net.evaluate([4., 12., 0., 0.])[0] > 0.9);
    }

    fn check_clearance(catalog: &Catalog, house: &House) {
        let mut count = 0;
        catalog.layout(house, |_, [x, y, z], [w, d, h]| {
            count += 1;
            let margin = house.thickness - 0.0001;
            assert!(x - w / 2. >= margin && x + w / 2. <= house.width - margin);
            assert!(y - d / 2. >= margin && y + d / 2. <= house.depth - margin);
            assert!(z - h / 2. >= -0.0001 && z + h / 2. <= house.height + 0.0001);
            assert!((x - house.door).abs() - w / 2. >= house.door_width / 2. + 0.15);
            if x < house.door {
                assert!(y - d / 2. >= house.thickness + 1.65);
            }
        });
        assert!(count >= 14);
    }

    #[test]
    fn furnishings_leave_door_and_window_routes_open() -> Result<()> {
        let catalog = Catalog::new();
        let mut house = House {
            storeys: 1,
            upper_floor: 0.,
            upper_height: 0.,
            bays: vec![],
            origin: [10., 25., 200.],
            along: [0., 1.],
            thickness: 0.2,
            height: 2.58,
            width: 11.,
            depth: 14.,
            door: 5.5,
            door_width: 1.9,
            door_height: 2.4,
            window: 2.5,
            window_width: 2.0,
            window_height: 1.68,
            sill: 0.72,
        };
        for width in [6.4, 8., 10., 13., 19., 22.] {
            house.width = width;
            house.door = 0.60 * width;
            for depth in [7.2, 8.8, 9.4, 12., 16., 23.] {
                house.depth = depth;
                check_clearance(&catalog, &house);
            }
        }
        let glb = catalog.scene(std::slice::from_ref(&house))?;
        let end = u32::from_le_bytes(glb[12..16].try_into()?) as usize + 20;
        let doc: Value = serde_json::from_slice(&glb[20..end])?;
        assert_eq!(doc["images"].as_array().unwrap().len(), 30);
        let lights = doc["scenes"][0]["extras"]["roomLights"].as_array().unwrap();
        assert!(lights.len() >= 2 && lights.iter().all(|v| v.as_array().unwrap().len() == 8));
        assert!(
            doc["materials"]
                .as_array()
                .unwrap()
                .iter()
                .any(|m| m["normalTexture"].is_object())
        );
        assert_eq!(catalog.scene(std::slice::from_ref(&house))?, glb);
        Ok(())
    }
}
