use super::{Id, MusicPlayer};
use serde::{Deserialize, de::value::StrDeserializer};
use wasm_bindgen::prelude::*;

#[wasm_bindgen]
pub struct MusicTransport(MusicPlayer);

#[wasm_bindgen]
impl MusicTransport {
    #[wasm_bindgen(constructor)]
    pub fn new(index: &str, world: &str, seed: u32) -> Result<Self, JsError> {
        MusicPlayer::from_json(index, world, seed)
            .map(Self)
            .map_err(|s| JsError::new(&s))
    }
    pub fn action(&mut self, name: &str, value: Option<String>) -> bool {
        let id = Id::deserialize(StrDeserializer::<serde::de::value::Error>::new(name));
        id.is_ok_and(|id| self.0.action(id, value.as_deref()))
    }
    pub fn transport(&mut self, button: u8) -> bool {
        self.0.transport(button)
    }
    pub fn restore(&mut self, genre: Option<String>, file: Option<String>, shuffle: bool) {
        self.0.restore(genre.as_deref(), file.as_deref(), shuffle);
    }
    pub fn reset(&mut self) {
        self.0.reset();
    }
    pub fn fail(&mut self) {
        self.0.fail();
    }
    pub fn gain(&self, volume: f32, ducked: bool) -> f32 {
        self.0.gain(volume, ducked)
    }
    #[wasm_bindgen(getter)]
    pub fn revision(&self) -> u32 {
        self.0.revision()
    }
    #[wasm_bindgen(getter)]
    pub fn button(&self) -> u8 {
        self.0.button()
    }
    #[wasm_bindgen(getter)]
    pub fn genre(&self) -> String {
        self.0.genre().to_owned()
    }
    #[wasm_bindgen(getter)]
    pub fn playing(&self) -> bool {
        self.0.playing()
    }
    #[wasm_bindgen(getter)]
    pub fn shuffled(&self) -> bool {
        self.0.shuffled()
    }
    #[wasm_bindgen(getter)]
    pub fn list(&self) -> Result<JsValue, JsError> {
        Ok(serde_wasm_bindgen::to_value(
            &self.0.list().collect::<Vec<_>>(),
        )?)
    }
    #[wasm_bindgen(getter)]
    pub fn genres(&self) -> Result<JsValue, JsError> {
        Ok(serde_wasm_bindgen::to_value(&self.0.genres()[1..])?)
    }
    #[wasm_bindgen(getter)]
    pub fn current(&self) -> Result<JsValue, JsError> {
        Ok(serde_wasm_bindgen::to_value(self.0.current())?)
    }
}
