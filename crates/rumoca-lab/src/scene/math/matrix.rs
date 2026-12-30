use super::*;
use glam::{DMat3, DMat4, DQuat, DVec3};

macro_rules! matrix {
    ($name:ident, $raw:ident) => {
        value!($name, $raw, $raw::IDENTITY);

        #[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
        impl $name {
            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
            pub fn new() -> Self {
                Self::default()
            }

            pub fn identity(&self) {
                self.set_raw($raw::IDENTITY);
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = fromArray))]
            pub fn from_array(&self, data: &[f64], offset: Option<usize>) {
                if let Some(cols) = array(data, offset) {
                    self.set_raw($raw::from_cols_array(cols));
                }
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
            pub fn elements(&self) -> Vec<f64> {
                self.get().to_cols_array().into()
            }

            pub fn determinant(&self) -> f64 {
                self.get().determinant()
            }

            pub fn invert(&self) {
                let m = self.get();
                self.set_raw(if m.determinant() == 0. {
                    $raw::ZERO
                } else {
                    m.inverse()
                });
            }

            pub fn transpose(&self) {
                self.set_raw(self.get().transpose());
            }

            pub fn multiply(&self, other: &Self) {
                self.multiply_matrices(self, other);
            }

            pub fn premultiply(&self, other: &Self) {
                self.multiply_matrices(other, self);
            }

            #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = multiplyMatrices))]
            pub fn multiply_matrices(&self, a: &Self, b: &Self) {
                self.set_raw(a.get() * b.get());
            }
        }
    };
}

matrix!(Matrix3, DMat3);
matrix!(Matrix4, DMat4);

impl Matrix3 {
    pub(crate) fn normal_of(matrix: DMat4) -> DMat3 {
        let linear = DMat3::from_mat4(matrix);
        if linear.determinant() == 0. {
            DMat3::ZERO
        } else {
            linear.inverse().transpose()
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Matrix3 {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromMatrix4))]
    pub fn set_from_matrix4(&self, matrix: &Matrix4) {
        self.set_raw(DMat3::from_mat4(matrix.get()));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = getNormalMatrix))]
    pub fn get_normal_matrix(&self, matrix: &Matrix4) {
        self.set_raw(Self::normal_of(matrix.get()));
    }
}

impl Matrix4 {
    fn parts(&self) -> (DVec3, DQuat, DVec3) {
        let m = self.get();
        let linear = DMat3::from_mat4(m);
        if linear.determinant() == 0. {
            let scale = DVec3::new(
                linear.x_axis.length(),
                linear.y_axis.length(),
                linear.z_axis.length(),
            );
            return (scale, DQuat::IDENTITY, m.w_axis.truncate());
        }
        let (scale, q, p) = m.to_scale_rotation_translation();
        (scale, rotation::unit(q), p)
    }

    pub(crate) fn rotation(&self) -> DQuat {
        self.parts().1
    }

    pub(super) fn max_scale(&self) -> f64 {
        let m = DMat3::from_mat4(self.get());
        m.x_axis
            .length_squared()
            .max(m.y_axis.length_squared())
            .max(m.z_axis.length_squared())
            .sqrt()
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Matrix4 {
    pub fn compose(&self, position: &Vector3, rotation: &Quaternion, scale: &Vector3) {
        self.set_raw(DMat4::from_scale_rotation_translation(
            scale.get(),
            rotation::unit(rotation.get()),
            position.get(),
        ));
    }

    pub fn decompose(&self, position: &Vector3, rotation: &Quaternion, scale: &Vector3) {
        let (s, q, p) = self.parts();
        position.set_raw(p);
        rotation.set_raw(q);
        scale.set_raw(s);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = extractRotation))]
    pub fn extract_rotation(&self, matrix: &Self) {
        self.set_raw(DMat4::from_quat(matrix.rotation()));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeBasis))]
    pub fn make_basis(&self, x: &Vector3, y: &Vector3, z: &Vector3) {
        let basis = DMat3::from_cols(x.get(), y.get(), z.get());
        self.set_raw(DMat4::from_mat3(basis));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeRotationFromQuaternion))]
    pub fn make_rotation_from_quaternion(&self, rotation: &Quaternion) {
        self.set_raw(DMat4::from_quat(rotation::unit(rotation.get())));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeRotationX))]
    pub fn make_rotation_x(&self, radians: f64) {
        self.set_raw(DMat4::from_rotation_x(radians));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeRotationY))]
    pub fn make_rotation_y(&self, radians: f64) {
        self.set_raw(DMat4::from_rotation_y(radians));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeRotationZ))]
    pub fn make_rotation_z(&self, radians: f64) {
        self.set_raw(DMat4::from_rotation_z(radians));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeTranslation))]
    pub fn make_translation(&self, x: f64, y: f64, z: f64) {
        self.set_raw(DMat4::from_translation(DVec3::new(x, y, z)));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeScale))]
    pub fn make_scale(&self, x: f64, y: f64, z: f64) {
        self.set_raw(DMat4::from_scale(DVec3::new(x, y, z)));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setPosition))]
    pub fn set_position(&self, position: &Vector3) {
        let mut m = self.get();
        m.w_axis = position.get().extend(m.w_axis.w);
        self.set_raw(m);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = lookAt))]
    pub fn look_at(&self, eye: &Vector3, target: &Vector3, up: &Vector3) {
        let z = (eye.get() - target.get()).normalize_or(DVec3::Z);
        let x = up
            .get()
            .cross(z)
            .try_normalize()
            .unwrap_or_else(|| z.any_orthonormal_vector());
        let y = z.cross(x);
        self.set_raw(DMat4::from_cols(
            x.extend(0.),
            y.extend(0.),
            z.extend(0.),
            self.get().w_axis,
        ));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makePerspective))]
    pub fn make_perspective(
        &self,
        left: f64,
        right: f64,
        top: f64,
        bottom: f64,
        near: f64,
        far: f64,
    ) {
        self.set_raw(glam::dcamera::rh::proj::opengl::frustum(
            left, right, bottom, top, near, far,
        ));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = getMaxScaleOnAxis))]
    pub fn get_max_scale_on_axis(&self) -> f64 {
        self.max_scale()
    }
}
