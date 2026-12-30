use super::*;
use glam::{DVec2, DVec3, DVec4};

macro_rules! vector {
    ($name:ident, $raw:ident, $( $field:ident : $setter:ident = $default:literal ),+) => {
        value!($name, $raw, $raw::new($($default),+));
        components!($name, $($field : $setter => $field),+);

        #[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
        impl $name {
            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
            pub fn new($($field: Option<f64>),+) -> Self {
                Self::from($raw::new($($field.unwrap_or($default)),+))
            }

            pub fn set(&self, $($field: f64),+) {
                self.set_raw($raw::new($($field),+));
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setScalar))]
            pub fn set_scalar(&self, value: f64) {
                self.set_raw($raw::splat(value));
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = fromArray))]
            pub fn from_array(&self, values: &[f64], offset: Option<usize>) {
                if let Some(v) = array(values, offset) {
                    self.set_raw($raw::from_array(*v));
                }
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
            pub fn elements(&self) -> Vec<f64> {
                self.get().to_array().into()
            }

            pub fn add(&self, other: &Self) {
                self.set_raw(self.get() + other.get());
            }

            pub fn sub(&self, other: &Self) {
                self.set_raw(self.get() - other.get());
            }

            pub fn multiply(&self, other: &Self) {
                self.set_raw(self.get() * other.get());
            }

            pub fn divide(&self, other: &Self) {
                self.set_raw(self.get() / other.get());
            }

            pub fn min(&self, other: &Self) {
                self.set_raw(self.get().min(other.get()));
            }

            pub fn max(&self, other: &Self) {
                self.set_raw(self.get().max(other.get()));
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = addVectors))]
            pub fn add_vectors(&self, a: &Self, b: &Self) {
                self.set_raw(a.get() + b.get());
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = subVectors))]
            pub fn sub_vectors(&self, a: &Self, b: &Self) {
                self.set_raw(a.get() - b.get());
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = addScaledVector))]
            pub fn add_scaled_vector(&self, v: &Self, scale: f64) {
                self.set_raw(self.get() + v.get() * scale);
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = multiplyScalar))]
            pub fn multiply_scalar(&self, factor: f64) {
                self.set_raw(self.get() * factor);
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = divideScalar))]
            pub fn divide_scalar(&self, factor: f64) {
                self.set_raw(self.get() / factor);
            }

            pub fn negate(&self) {
                self.set_raw(-self.get());
            }

            pub fn dot(&self, other: &Self) -> f64 {
                self.get().dot(other.get())
            }

            pub fn length(&self) -> f64 {
                self.get().length()
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = lengthSq))]
            pub fn length_sq(&self) -> f64 {
                self.get().length_squared()
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = distanceTo))]
            pub fn distance_to(&self, other: &Self) -> f64 {
                self.get().distance(other.get())
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = distanceToSquared))]
            pub fn distance_to_squared(&self, other: &Self) -> f64 {
                self.get().distance_squared(other.get())
            }

            pub fn normalize(&self) {
                self.set_raw(self.get().normalize_or_zero());
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setLength))]
            pub fn set_length(&self, length: f64) {
                self.set_raw(self.get().normalize_or_zero() * length);
            }

            pub fn lerp(&self, target: &Self, t: f64) {
                self.set_raw(self.get().lerp(target.get(), t));
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = lerpVectors))]
            pub fn lerp_vectors(&self, a: &Self, b: &Self, t: f64) {
                self.set_raw(a.get().lerp(b.get(), t));
            }
        }
    };
}

vector!(Vector2, DVec2, x: set_x = 0., y: set_y = 0.);
vector!(Vector3, DVec3, x: set_x = 0., y: set_y = 0., z: set_z = 0.);
vector!(Vector4, DVec4, x: set_x = 0., y: set_y = 0., z: set_z = 0., w: set_w = 1.);

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Vector3 {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = angleTo))]
    pub fn angle_to(&self, other: &Self) -> f64 {
        match (self.get().try_normalize(), other.get().try_normalize()) {
            (Some(a), Some(b)) => a.dot(b).clamp(-1., 1.).acos(),
            _ => std::f64::consts::FRAC_PI_2,
        }
    }

    pub fn cross(&self, other: &Self) {
        self.cross_vectors(self, other);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = crossVectors))]
    pub fn cross_vectors(&self, a: &Self, b: &Self) {
        self.set_raw(a.get().cross(b.get()));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyQuaternion))]
    pub fn apply_quaternion(&self, rotation: &Quaternion) {
        self.set_raw(rotation.get() * self.get());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyAxisAngle))]
    pub fn apply_axis_angle(&self, axis: &Self, angle: f64) {
        if let Some(unit) = axis.get().try_normalize() {
            self.set_raw(glam::DQuat::from_axis_angle(unit, angle) * self.get());
        }
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyMatrix3))]
    pub fn apply_matrix3(&self, matrix: &Matrix3) {
        self.set_raw(matrix.get() * self.get());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyNormalMatrix))]
    pub fn apply_normal_matrix(&self, matrix: &Matrix3) {
        self.set_raw((matrix.get() * self.get()).normalize_or_zero());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyMatrix4))]
    pub fn apply_matrix4(&self, matrix: &Matrix4) {
        self.set_raw(matrix.get().project_point3(self.get()));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = transformDirection))]
    pub fn transform_direction(&self, matrix: &Matrix4) {
        self.set_raw(
            matrix
                .get()
                .transform_vector3(self.get())
                .normalize_or_zero(),
        );
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromMatrixPosition))]
    pub fn set_from_matrix_position(&self, matrix: &Matrix4) {
        self.set_raw(matrix.get().w_axis.truncate());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromMatrixColumn))]
    pub fn set_from_matrix_column(&self, matrix: &Matrix4, index: usize) {
        if index < 4 {
            self.set_raw(matrix.get().col(index).truncate());
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Vector4 {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyMatrix4))]
    pub fn apply_matrix4(&self, matrix: &Matrix4) {
        self.set_raw(matrix.get() * self.get());
    }
}
