//! Pure tile builder. The worker owns weights, the driver supplies a single
//! requested LOD and a ground patch or deterministic sequence of parcels.
#![cfg(any(target_arch = "wasm32", feature = "native-runtime"))]
mod geodata;
mod geometry;
mod inference;
mod interiors;
mod materials;
mod mesh;
mod parcel;
mod patch;
mod rules;
mod streets;
// Only generated Rust from the compiler is included in this module.
// SPEC_0021: Exception - only compiler-generated Rust is included; template complexity is governed at its emitter.
#[allow(
    dead_code,
    unexpected_cfgs,
    non_snake_case,
    clippy::all,
    clippy::too_many_lines,
    clippy::excessive_nesting
)]
mod kernel {
    include!(concat!(env!("OUT_DIR"), "/kernel.rs"));
}

#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct CityBuilder(inference::Model);

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl CityBuilder {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new(weights: &[u8]) -> Result<CityBuilder, String> {
        inference::Model::decode(weights)
            .map(Self)
            .map_err(|e| e.to_string())
    }
    pub fn generate_near(
        &self,
        bytes: &[u8],
        east: f64,
        south: f64,
        radius: f64,
    ) -> Result<Vec<u8>, String> {
        let parcels: Vec<parcel::Input> =
            serde_json::from_slice(bytes).map_err(|e| e.to_string())?;
        parcel::generate_near(&self.0, &parcels, east, south, radius).map_err(|e| e.to_string())
    }

    pub fn generate_roads(&self, bytes: &[u8], detailed: bool) -> Result<Vec<u8>, String> {
        let recipe: streets::page::Recipe =
            serde_json::from_slice(bytes).map_err(|e| e.to_string())?;
        recipe.level(detailed).map_err(|e| e.to_string())
    }
    pub fn generate_streets(&self, bytes: &[u8]) -> Result<Vec<u8>, String> {
        self.generate_roads(bytes, true)
    }
    pub fn generate_lawn(&self, bytes: &[u8]) -> Result<Vec<u8>, String> {
        let lawn: patch::lawn::Lawn = serde_json::from_slice(bytes).map_err(|e| e.to_string())?;
        lawn.generate().map_err(|e| e.to_string())
    }
    pub fn generate(&self, bytes: &[u8], near: bool) -> Result<Vec<u8>, String> {
        if bytes.iter().find(|b| !b.is_ascii_whitespace()) == Some(&b'{') {
            let patch: patch::Patch = serde_json::from_slice(bytes).map_err(|e| e.to_string())?;
            return patch.generate(near).map_err(|e| e.to_string());
        }
        let parcels: Vec<parcel::Input> =
            serde_json::from_slice(bytes).map_err(|e| e.to_string())?;
        parcel::generate(&self.0, &parcels, near).map_err(|e| e.to_string())
    }
}
