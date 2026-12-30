//! Deterministic, camera-local undergrowth sampled on the actual streamed surfaces.
use crate::projection::scene_projection;
use std::collections::{BTreeMap, BTreeSet};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;
mod geometry;
mod index;
#[cfg(test)]
mod tests;

include!(concat!(
    env!("OUT_DIR"),
    "/crates/rumoca-lab/src/scene/generated/turf_names.rs"
));
scene_projection!(window, "turf_window");
type Key = (i32, i32);

struct Window {
    eye: [i32; 3],
    side: f32,
    span: f32,
    radius: i32,
    steps: u32,
    styles: u32,
    leaves: u32,
    margin: f32,
    budget: usize,
}

impl Window {
    fn at(x: f32, y: f32, z: f32) -> Self {
        let [
            a,
            b,
            c,
            side,
            span,
            radius,
            steps,
            styles,
            leaves,
            margin,
            budget,
        ] = window::sample(
            &[x.into(), y.into(), z.into()],
            [
                "tileX",
                "tileY",
                "tileZ",
                "side",
                "span",
                "radius",
                "steps",
                "styles",
                "leaves",
                "margin",
                "newPatches",
            ],
        )
        .expect("Turf.Window");
        Self {
            eye: [a as i32, b as i32, c as i32],
            side: side as f32,
            span: span as f32,
            radius: radius as i32,
            steps: steps as u32,
            styles: styles as u32,
            leaves: leaves as u32,
            margin: margin as f32,
            budget: budget as usize,
        }
    }

    fn keys(&self) -> Vec<Key> {
        let [x, _, z] = self.eye;
        let r = self.radius;
        let mut keys: Vec<_> = (z.saturating_sub(r)..=z.saturating_add(r))
            .flat_map(move |k| (x.saturating_sub(r)..=x.saturating_add(r)).map(move |i| (i, k)))
            .collect();
        keys.sort_by_key(|&(i, k)| (i - x).pow(2) + (k - z).pow(2));
        keys
    }
}

/// An empty positions buffer retires a previously visible patch.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
#[derive(Default)]
pub struct TurfPatch {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(skip))]
    pub key: String,
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(skip))]
    pub positions: Vec<f32>,
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(skip))]
    pub colors: Vec<f32>,
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(skip))]
    pub uv: Vec<f32>,
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(skip))]
    pub normals: Vec<f32>,
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(skip))]
    pub indices: Vec<u32>,
}

#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
impl TurfPatch {
    pub fn key(&self) -> String {
        self.key.clone()
    }
    pub fn positions(&mut self) -> Vec<f32> {
        std::mem::take(&mut self.positions)
    }
    pub fn colors(&mut self) -> Vec<f32> {
        std::mem::take(&mut self.colors)
    }
    pub fn uv(&mut self) -> Vec<f32> {
        std::mem::take(&mut self.uv)
    }
    pub fn normals(&mut self) -> Vec<f32> {
        std::mem::take(&mut self.normals)
    }
    pub fn indices(&mut self) -> Vec<u32> {
        std::mem::take(&mut self.indices)
    }
}

impl TurfPatch {
    fn empty((x, z): Key) -> Self {
        Self {
            key: format!("{x},{z}"),
            ..Self::default()
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct Turf {
    window: Window,
    styles: Vec<TurfPatch>,
    sources: BTreeMap<u32, index::Surface>,
    resident: BTreeMap<Key, Vec<f32>>,
    dirty: BTreeSet<Key>,
    changed: bool,
}

impl Default for Turf {
    fn default() -> Self {
        Self::new()
    }
}

impl Turf {
    fn invalidate(&mut self, surface: &index::Surface) {
        self.changed = true;
        self.dirty.extend(
            self.resident
                .keys()
                .copied()
                .filter(|&key| surface.touches(key)),
        );
    }

    fn sample(&self, key: Key) -> Vec<geometry::Root> {
        let mut roots = geometry::roots(key, &self.window);
        for surface in self.sources.values().filter(|s| s.touches(key)) {
            surface.sample(key, &self.window, &mut roots);
        }
        roots
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Turf {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        let window = Window::at(0., 0., 0.);
        Self {
            styles: geometry::palette(&window),
            window,
            sources: BTreeMap::new(),
            resident: BTreeMap::new(),
            dirty: BTreeSet::new(),
            changed: false,
        }
    }

    pub fn accepts(material: &str) -> bool {
        let name = material.to_ascii_lowercase();
        name == LAWN || MASK.split('|').any(|s| name == s)
    }

    /// Mesh positions use the same east, up, south frame as the observer.
    pub fn add(
        &mut self,
        id: u32,
        material: &str,
        positions: &[f32],
        indices: &[u32],
    ) -> Result<(), String> {
        if !Self::accepts(material) {
            return Err(format!("Unsupported turf layer {material}"));
        }
        let surface = index::Surface::new(
            material.eq_ignore_ascii_case(LAWN),
            positions,
            indices,
            &self.window,
        )?;
        self.remove(id);
        self.invalidate(&surface);
        self.sources.insert(id, surface);
        Ok(())
    }

    pub fn remove(&mut self, id: u32) {
        if let Some(surface) = self.sources.remove(&id) {
            self.invalidate(&surface);
        }
    }

    pub fn update(&mut self, x: f32, y: f32, z: f32) -> Vec<TurfPatch> {
        if ![x, y, z].iter().all(|v| v.is_finite()) {
            return Vec::new();
        }
        let window = Window::at(x, y, z);
        if !self.changed && window.eye == self.window.eye {
            return Vec::new();
        }
        self.window = window;
        self.changed = false;
        let mut out = Vec::new();
        let mut old = std::mem::take(&mut self.resident);
        let mut budget = self.window.budget;
        for key in self.window.keys() {
            if !self.sources.values().any(|s| s.grows(key, &self.window)) {
                continue;
            }
            let was = old.remove(&key);
            // A mask change on a visible patch must take effect immediately.
            // Only defer new patches, reconsidering their priority at the next eye position.
            if was.is_none() {
                if budget == 0 {
                    self.changed = true;
                    continue;
                }
                budget -= 1;
            }
            if !self.dirty.contains(&key)
                && let Some(heights) = was
            {
                self.resident.insert(key, heights);
                continue;
            }
            // Plant style and horizontal position depend only on the cell. Compare
            // the heights before uploading any vertices for a new overlapping mesh.
            let roots = self.sample(key);
            let mut heights: Vec<_> = roots
                .iter()
                .map(|p| if p.masked { f32::NEG_INFINITY } else { p.y })
                .collect();
            if !heights.iter().any(|y| y.is_finite()) {
                heights.clear();
            }
            if was.as_deref().unwrap_or_default() != heights {
                let mut patch = TurfPatch::empty(key);
                geometry::emit(&mut patch, &roots, &self.styles);
                out.push(patch);
            }
            self.resident.insert(key, heights);
        }
        self.dirty.clear();
        out.extend(
            old.into_iter()
                .filter(|(_, heights)| !heights.is_empty())
                .map(|(key, _)| TurfPatch::empty(key)),
        );
        out
    }
}
