use super::*;
use glam::DVec3;

value!(Color, DVec3, DVec3::ONE);
components!(Color, r:set_r=>x, g:set_g=>y, b:set_b=>z);

fn linear(c: f64) -> f64 {
    if c <= 0.04045 {
        c / 12.92
    } else {
        ((c + 0.055) / 1.055).powf(2.4)
    }
}

fn srgb(c: f64) -> f64 {
    if c <= 0.0031308 {
        12.92 * c
    } else {
        1.055 * c.powf(1. / 2.4) - 0.055
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Color {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new(red: Option<f64>, green: Option<f64>, blue: Option<f64>) -> Self {
        let color = Self::default();
        match (red, green, blue) {
            (Some(r), Some(g), Some(b)) => color.set_rgb(r, g, b),
            (Some(hex), None, None) => color.set_hex(hex as u32),
            _ => {}
        }
        color
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setHex))]
    pub fn set_hex(&self, rgb: u32) {
        let channel = |shift: u32| linear(f64::from((rgb >> shift) & 255) / 255.);
        self.set_rgb(channel(16), channel(8), channel(0));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = getHex))]
    pub fn get_hex(&self) -> u32 {
        let channel = |x: f64| (srgb(x.clamp(0., 1.)) * 255.).round() as u32;
        (channel(self.r()) << 16) | (channel(self.g()) << 8) | channel(self.b())
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setRGB))]
    pub fn set_rgb(&self, r: f64, g: f64, b: f64) {
        self.set_raw(DVec3::new(r, g, b));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = fromArray))]
    pub fn from_array(&self, values: &[f64], offset: Option<usize>) {
        if let Some(v) = array(values, offset) {
            self.set_raw(DVec3::from_array(*v));
        }
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn elements(&self) -> Vec<f64> {
        self.get().to_array().into()
    }

    pub fn lerp(&self, other: &Self, amount: f64) {
        self.set_raw(self.get().lerp(other.get(), amount));
    }

    pub fn multiply(&self, other: &Self) {
        self.set_raw(self.get() * other.get());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = multiplyScalar))]
    pub fn multiply_scalar(&self, scale: f64) {
        self.set_raw(self.get() * scale);
    }
}
