use super::*;
use glam::{DQuat, DVec3, EulerRot};

value!(Quaternion, DQuat, DQuat::IDENTITY);
components!(Quaternion, x:set_x=>x, y:set_y=>y, z:set_z=>z, w:set_w=>w);

pub(in crate::scene) fn unit(q: DQuat) -> DQuat {
    if q.length_squared() > 0. && q.is_finite() {
        q.normalize()
    } else {
        DQuat::IDENTITY
    }
}

// glam takes angles in rotation order. The scene stores x, y, z in axis order.
fn euler_order(name: Option<&str>) -> (EulerRot, [usize; 3]) {
    match name {
        Some("XZY") => (EulerRot::XZY, [0, 2, 1]),
        Some("YXZ") => (EulerRot::YXZ, [1, 0, 2]),
        Some("YZX") => (EulerRot::YZX, [1, 2, 0]),
        Some("ZXY") => (EulerRot::ZXY, [2, 0, 1]),
        Some("ZYX") => (EulerRot::ZYX, [2, 1, 0]),
        _ => (EulerRot::XYZ, [0, 1, 2]),
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Vector3 {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromQuaternion))]
    pub fn set_from_quaternion(&self, q: &Quaternion, order: Option<String>) {
        let (sequence, [i, j, k]) = euler_order(order.as_deref());
        let mut angles = DVec3::ZERO;
        (angles[i], angles[j], angles[k]) = unit(q.get()).to_euler(sequence);
        self.set_raw(angles);
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Quaternion {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new(x: Option<f64>, y: Option<f64>, z: Option<f64>, w: Option<f64>) -> Self {
        DQuat::from_xyzw(
            x.unwrap_or_default(),
            y.unwrap_or_default(),
            z.unwrap_or_default(),
            w.unwrap_or(1.),
        )
        .into()
    }

    pub fn set(&self, x: f64, y: f64, z: f64, w: f64) {
        self.set_raw(DQuat::from_xyzw(x, y, z, w));
    }

    pub fn identity(&self) {
        self.set_raw(DQuat::IDENTITY);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = fromArray))]
    pub fn from_array(&self, values: &[f64], offset: Option<usize>) {
        if let Some(v) = array(values, offset) {
            self.set_raw(DQuat::from_array(*v));
        }
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn elements(&self) -> Vec<f64> {
        self.get().to_array().into()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromEuler))]
    pub fn set_from_euler(&self, x: f64, y: f64, z: f64, order: Option<String>) {
        let (sequence, [i, j, k]) = euler_order(order.as_deref());
        let angles = [x, y, z];
        self.set_raw(DQuat::from_euler(sequence, angles[i], angles[j], angles[k]));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromAxisAngle))]
    pub fn set_from_axis_angle(&self, axis: &Vector3, angle: f64) {
        self.set_raw(
            axis.get()
                .try_normalize()
                .map_or(DQuat::IDENTITY, |v| DQuat::from_axis_angle(v, angle)),
        );
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromRotationMatrix))]
    pub fn set_from_rotation_matrix(&self, matrix: &Matrix4) {
        self.set_raw(matrix.rotation());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromUnitVectors))]
    pub fn set_from_unit_vectors(&self, from: &Vector3, to: &Vector3) {
        let axes = from.get().try_normalize().zip(to.get().try_normalize());
        self.set_raw(axes.map_or(DQuat::IDENTITY, |(a, b)| DQuat::from_rotation_arc(a, b)));
    }

    pub fn multiply(&self, other: &Self) {
        self.multiply_quaternions(self, other);
    }

    pub fn premultiply(&self, other: &Self) {
        self.multiply_quaternions(other, self);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = multiplyQuaternions))]
    pub fn multiply_quaternions(&self, a: &Self, b: &Self) {
        self.set_raw(a.get() * b.get());
    }

    pub fn dot(&self, other: &Self) -> f64 {
        self.get().dot(other.get())
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = angleTo))]
    pub fn angle_to(&self, other: &Self) -> f64 {
        2. * unit(self.get()).dot(unit(other.get())).abs().min(1.).acos()
    }

    pub fn length(&self) -> f64 {
        self.get().length()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = lengthSq))]
    pub fn length_sq(&self) -> f64 {
        self.get().length_squared()
    }

    pub fn normalize(&self) {
        self.set_raw(unit(self.get()));
    }

    pub fn conjugate(&self) {
        self.set_raw(self.get().conjugate());
    }

    pub fn invert(&self) {
        self.conjugate();
    }

    pub fn slerp(&self, target: &Self, t: f64) {
        self.slerp_quaternions(self, target, t);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = slerpQuaternions))]
    pub fn slerp_quaternions(&self, a: &Self, b: &Self, t: f64) {
        self.set_raw(unit(a.get()).slerp(unit(b.get()), t));
    }
}
