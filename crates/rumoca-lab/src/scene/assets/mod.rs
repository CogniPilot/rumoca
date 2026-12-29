//! Checked binary glTF scene data shared by native and browser viewports.
#[cfg(all(test, feature = "chart-tools"))]
mod benchmark;
mod layout;
mod schema;
mod skin;
pub use skin::Skin;
#[cfg(test)]
mod tests;
mod validate;

use layout::{Layout, integer};
use serde_json::Value;
use std::ops::Range;
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

type Result<T> = std::result::Result<T, String>;

/// Encoded images stay in the original file until the host requests a codec.
/// Accessor numbers in the public interface are the original glTF indices.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct SceneAsset {
    bytes: Vec<u8>,
    root: Value,
    layouts: Vec<Layout>,
    views: Vec<Range<usize>>,
}

impl SceneAsset {
    pub fn new(bytes: Vec<u8>) -> Result<Self> {
        let (mut root, binary) = layout::chunks(&bytes)?;
        schema::read(&mut root)?;
        let views = layout::buffer_views(&root, &binary)?;
        let rows = schema::array(&root, "bufferViews")?;
        let layouts = schema::array(&root, "accessors")?
            .iter()
            .map(|a| Layout::read(a, rows, &views))
            .collect::<Result<Vec<_>>>()?;
        for (i, layout) in layouts.iter().enumerate() {
            root["accessors"][i]["itemSize"] = layout.size.into();
        }
        validate::scene(&root, &layouts)?;
        Ok(Self {
            bytes,
            root,
            layouts,
            views,
        })
    }

    pub fn metadata(&self) -> &Value {
        &self.root
    }

    fn accessor(&self, index: usize) -> Result<&Layout> {
        self.layouts
            .get(index)
            .ok_or_else(|| format!("Missing glTF accessor {index}"))
    }

    pub fn values(&self, index: usize) -> Result<Vec<f32>> {
        Ok(self.accessor(index)?.values(&self.bytes))
    }

    pub fn indices(&self, index: usize) -> Result<Vec<u32>> {
        self.accessor(index)?.indices(&self.bytes)
    }

    pub fn image(&self, index: usize) -> Result<&[u8]> {
        let view = self.root["images"][index]
            .get("bufferView")
            .ok_or("Expected an embedded glTF image")?;
        let range = self
            .views
            .get(integer(view)?)
            .ok_or("Missing image buffer view")?;
        Ok(&self.bytes[range.clone()])
    }
}

#[cfg(target_arch = "wasm32")]
#[wasm_bindgen]
impl SceneAsset {
    #[wasm_bindgen(constructor)]
    pub fn from_bytes(bytes: Vec<u8>) -> std::result::Result<SceneAsset, JsError> {
        Self::new(bytes).map_err(|e| JsError::new(&e))
    }

    #[wasm_bindgen(js_name=metadata)]
    pub fn js_metadata(&self) -> std::result::Result<JsValue, JsError> {
        use serde::Serialize;
        Ok(self
            .root
            .serialize(&serde_wasm_bindgen::Serializer::json_compatible())?)
    }

    #[wasm_bindgen(js_name=values)]
    pub fn js_values(&self, index: usize) -> std::result::Result<Vec<f32>, JsError> {
        self.values(index).map_err(|e| JsError::new(&e))
    }

    #[wasm_bindgen(js_name=indices)]
    pub fn js_indices(&self, index: usize) -> std::result::Result<Vec<u32>, JsError> {
        self.indices(index).map_err(|e| JsError::new(&e))
    }

    #[wasm_bindgen(js_name=image)]
    pub fn js_image(&self, index: usize) -> std::result::Result<Vec<u8>, JsError> {
        self.image(index)
            .map(|b| b.to_vec())
            .map_err(|e| JsError::new(&e))
    }
}
