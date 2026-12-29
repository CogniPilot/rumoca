use super::*;
use glam::{DMat3, DVec3, DVec4};

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
#[derive(Debug, Clone)]
pub struct Sphere {
    center: Vector3,
    radius: Cell<f64>,
}

impl Default for Sphere {
    fn default() -> Self {
        Self {
            center: Vector3::default(),
            radius: Cell::new(-1.),
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Sphere {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn set(&self, center: &Vector3, radius: f64) {
        self.center.copy(center);
        self.radius.set(radius);
    }

    pub fn copy(&self, other: &Self) {
        self.set(&other.center, other.radius());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = clone))]
    pub fn duplicate(&self) -> Self {
        self.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn center(&self) -> Vector3 {
        self.center.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn radius(&self) -> f64 {
        self.radius.get()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyMatrix4))]
    pub fn apply_matrix4(&self, transform: &Matrix4) {
        self.center.apply_matrix4(transform);
        self.radius.set(self.radius() * transform.max_scale());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = containsPoint))]
    pub fn contains_point(&self, point: &Vector3) -> bool {
        self.radius() >= 0. && point.distance_to_squared(&self.center) <= self.radius().powi(2)
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
#[derive(Debug, Clone)]
pub struct Box3 {
    min: Vector3,
    max: Vector3,
}

impl Default for Box3 {
    fn default() -> Self {
        Self {
            min: DVec3::splat(f64::INFINITY).into(),
            max: DVec3::splat(f64::NEG_INFINITY).into(),
        }
    }
}

impl Box3 {
    fn midpoint(&self) -> DVec3 {
        if self.is_empty() {
            DVec3::ZERO
        } else {
            (self.min.get() + self.max.get()) * 0.5
        }
    }

    fn dimensions(&self) -> DVec3 {
        if self.is_empty() {
            DVec3::ZERO
        } else {
            self.max.get() - self.min.get()
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Box3 {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn set(&self, min: &Vector3, max: &Vector3) {
        self.min.copy(min);
        self.max.copy(max);
    }

    pub fn copy(&self, other: &Self) {
        self.set(&other.min, &other.max);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = clone))]
    pub fn duplicate(&self) -> Self {
        self.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn min(&self) -> Vector3 {
        self.min.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(getter))]
    pub fn max(&self) -> Vector3 {
        self.max.clone()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = makeEmpty))]
    pub fn make_empty(&self) {
        self.copy(&Self::default());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = isEmpty))]
    pub fn is_empty(&self) -> bool {
        self.min.get().cmpgt(self.max.get()).any()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = getSize))]
    pub fn get_size(&self, target: &Vector3) {
        target.set_raw(self.dimensions());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = getCenter))]
    pub fn get_center(&self, target: &Vector3) {
        target.set_raw(self.midpoint());
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = getBoundingSphere))]
    pub fn get_bounding_sphere(&self, target: &Sphere) {
        target.center.set_raw(self.midpoint());
        target.radius.set(if self.is_empty() {
            -1.
        } else {
            self.dimensions().length() * 0.5
        });
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = expandByPoint))]
    pub fn expand_by_point(&self, point: &Vector3) {
        self.min.min(point);
        self.max.max(point);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = expandByScalar))]
    pub fn expand_by_scalar(&self, delta: f64) {
        self.min.set_raw(self.min.get() - DVec3::splat(delta));
        self.max.set_raw(self.max.get() + DVec3::splat(delta));
    }

    pub fn union(&self, other: &Self) {
        self.min.min(&other.min);
        self.max.max(&other.max);
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = containsPoint))]
    pub fn contains_point(&self, point: &Vector3) -> bool {
        self.min.get().cmple(point.get()).all() && point.get().cmple(self.max.get()).all()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = intersectsBox))]
    pub fn intersects_box(&self, other: &Self) -> bool {
        self.min.get().cmple(other.max.get()).all() && other.min.get().cmple(self.max.get()).all()
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = applyMatrix4))]
    pub fn apply_matrix4(&self, transform: &Matrix4) {
        if self.is_empty() {
            return;
        }
        // For an affine transform, each extremum is the sum of its signed
        // axis contributions. No corner allocation is needed.
        let m = transform.get();
        let center = m.transform_point3(self.midpoint());
        let half = DMat3::from_mat4(m).abs() * (self.dimensions() * 0.5);
        self.min.set_raw(center - half);
        self.max.set_raw(center + half);
    }

    /// Read tightly packed XYZ positions from one geometry attribute.
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromArray))]
    pub fn set_from_array(&self, xyz: &[f32]) {
        self.make_empty();
        for p in xyz.chunks_exact(3) {
            let point = DVec3::new(p[0].into(), p[1].into(), p[2].into());
            self.min.set_raw(self.min.get().min(point));
            self.max.set_raw(self.max.get().max(point));
        }
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
#[derive(Default)]
pub struct Frustum(Cell<[DVec4; 6]>);

impl Frustum {
    fn visible(&self, center: DVec3, radius: f64) -> bool {
        radius >= 0.
            && self
                .0
                .get()
                .iter()
                .all(|p| p.dot(center.extend(1.)) >= -radius)
    }
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl Frustum {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        Self::default()
    }

    /// The shared projection uses OpenGL clip coordinates before the backend's depth conversion.
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = setFromProjectionMatrix))]
    pub fn set_from_projection_matrix(&self, matrix: &Matrix4) {
        let rows = matrix.get().transpose();
        let (x, y, z, w) = (rows.x_axis, rows.y_axis, rows.z_axis, rows.w_axis);
        self.0
            .set([w + x, w - x, w + y, w - y, w + z, w - z].map(|p| {
                let length = p.truncate().length();
                if length > 0. { p / length } else { DVec4::ZERO }
            }));
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = intersectsSphere))]
    pub fn intersects_sphere(&self, sphere: &Sphere) -> bool {
        self.visible(sphere.center.get(), sphere.radius())
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = intersectsTransformedSphere))]
    pub fn intersects_transformed_sphere(&self, sphere: &Sphere, transform: &Matrix4) -> bool {
        self.visible(
            transform.get().transform_point3(sphere.center.get()),
            sphere.radius() * transform.max_scale(),
        )
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = intersectsBox))]
    pub fn intersects_box(&self, bounds: &Box3) -> bool {
        if bounds.is_empty() {
            return false;
        }
        let center = bounds.midpoint().extend(1.);
        let half = bounds.dimensions() * 0.5;
        self.0
            .get()
            .iter()
            .all(|p| p.dot(center) + p.truncate().abs().dot(half) >= 0.)
    }

    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(js_name = containsPoint))]
    pub fn contains_point(&self, point: &Vector3) -> bool {
        self.visible(point.get(), 0.)
    }
}
