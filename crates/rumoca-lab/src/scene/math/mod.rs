//! Double precision scene math. The browser owns object identities and the
//! renderer receives column-major transforms in the same order as glam.
use std::{cell::Cell, rc::Rc};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

// Shared references permit aliases such as m.multiplyMatrices(m, parent).
// Always read all operands before publishing the result.
macro_rules! value {
    ($name:ident, $value:ty, $default:expr) => {
        #[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
        #[derive(Debug)]
        pub struct $name(pub(super) Rc<Cell<$value>>);

        impl Clone for $name {
            fn clone(&self) -> Self {
                Self::from(self.get())
            }
        }

        impl From<$value> for $name {
            fn from(raw: $value) -> Self {
                Self(Rc::new(Cell::new(raw)))
            }
        }

        impl Default for $name {
            fn default() -> Self {
                Self::from($default)
            }
        }

        impl $name {
            pub(crate) fn get(&self) -> $value {
                self.0.get()
            }

            pub(crate) fn set_raw(&self, raw: $value) {
                self.0.set(raw);
            }
        }

        #[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
        impl $name {
            pub fn copy(&self, other: &Self) {
                self.set_raw(other.get());
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = clone))]
            pub fn duplicate(&self) -> Self {
                self.clone()
            }

            pub fn equals(&self, other: &Self) -> bool {
                self.get() == other.get()
            }
        }
    };
}

// A scene node exposes live components, while copying a pose must detach it.
macro_rules! handle {
    ($name:ident) => {
        impl $name {
            pub(super) fn handle(&self) -> Self {
                Self(Rc::clone(&self.0))
            }
        }
    };
}

macro_rules! components {
    ($name:ident, $( $property:ident : $setter:ident => $field:ident ),+) => {
        #[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
        impl $name {
            $(
                #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
                pub fn $property(&self) -> f64 {
                    self.get().$field
                }

                #[cfg_attr(target_arch = "wasm32", wasm_bindgen(setter))]
                pub fn $setter(&self, value: f64) {
                    let mut raw = self.get();
                    raw.$field = value;
                    self.set_raw(raw);
                }
            )+
        }
    };
}

fn array<const N: usize>(values: &[f64], offset: Option<usize>) -> Option<&[f64; N]> {
    values.get(offset.unwrap_or_default()..)?.first_chunk()
}

mod bounds;
mod color;
mod matrix;
mod rotation;
mod vector;

pub use bounds::{Box3, Frustum, Sphere};
pub use color::Color;
pub use matrix::{Matrix3, Matrix4};
pub use rotation::Quaternion;
pub(super) use rotation::unit;
pub use vector::{Vector2, Vector3, Vector4};

handle!(Vector3);
handle!(Quaternion);
handle!(Matrix4);

#[cfg(test)]
mod tests;
