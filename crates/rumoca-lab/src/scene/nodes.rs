//! One hierarchy for articulated links, imported transforms and cameras.
//! The local matrix can be authored directly or composed from live components.
mod links;
pub use links::SceneLinks;
use super::math::{Matrix4, Quaternion, Vector3};
use glam::{DMat4, DVec3};
use std::{
    cell::{Cell, RefCell},
    rc::{Rc, Weak},
};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod frustum {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/scene/generated/view_frustum.rs"));
}

struct Frame {
    parent: RefCell<Weak<Self>>,
    children: RefCell<Vec<Rc<Self>>>,
    position: Vector3,
    orientation: Quaternion,
    scale: Vector3,
    local: Matrix4,
    world: Matrix4,
    auto: Cell<bool>,
}

impl Default for Frame {
    fn default() -> Self {
        Self {
            parent: RefCell::default(),
            children: RefCell::default(),
            position: Vector3::default(),
            orientation: Quaternion::default(),
            scale: DVec3::ONE.into(),
            local: Matrix4::default(),
            world: Matrix4::default(),
            auto: Cell::new(true),
        }
    }
}

impl Frame {
    fn parent(&self) -> Option<Rc<Self>> {
        self.parent.borrow().upgrade()
    }

    fn compose(&self) {
        self.local.compose(&self.position, &self.orientation, &self.scale);
    }

    fn propagate(&self, parent: Option<DMat4>, descendants: bool) {
        if self.auto.get() {
            self.compose();
        }
        let local = self.local.get();
        let world = parent.map_or(local, |matrix| matrix * local);
        self.world.set_raw(world);
        if descendants {
            for child in self.children.borrow().iter() {
                child.propagate(Some(world), true);
            }
        }
    }

    fn update(&self, ancestors: bool, descendants: bool) {
        let parent = self.parent();
        if ancestors && let Some(frame) = &parent {
            frame.update(true, false);
        }
        self.propagate(parent.map(|p| p.world.get()), descendants);
    }
}

/// Node handles alias their components, so a streamed hierarchy needs one
/// host call per traversal. Parents are weak to release detached subtrees.
#[derive(Default)]
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct SceneNode(Rc<Frame>);

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl SceneNode {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn position(&self) -> Vector3 {
        self.0.position.handle()
    }

    pub fn orientation(&self) -> Quaternion {
        self.0.orientation.handle()
    }

    pub fn scale(&self) -> Vector3 {
        self.0.scale.handle()
    }

    pub fn local(&self) -> Matrix4 {
        self.0.local.handle()
    }

    pub fn world(&self) -> Matrix4 {
        self.0.world.handle()
    }

    pub fn automatic(&self, value: bool) {
        self.0.auto.set(value);
    }

    pub fn compose(&self) {
        self.0.compose();
    }

    pub fn update(&self, ancestors: bool, descendants: bool) {
        self.0.update(ancestors, descendants);
    }

    pub fn detach(&self) {
        if let Some(parent) = self.0.parent.take().upgrade() {
            parent.children.borrow_mut().retain(|other| !Rc::ptr_eq(other, &self.0));
        }
    }

    pub fn attach(&self, child: &SceneNode) -> Result<(), String> {
        let mut cursor = Some(Rc::clone(&self.0));
        while let Some(parent) = cursor {
            if Rc::ptr_eq(&parent, &child.0) {
                return Err("Cyclic scene attachment".to_string());
            }
            cursor = parent.parent();
        }
        child.detach();
        child.0.parent.replace(Rc::downgrade(&self.0));
        self.0.children.borrow_mut().push(Rc::clone(&child.0));
        Ok(())
    }

    /// Aim a camera's negative Z axis, or an object's positive Z, in world space.
    pub fn aim(&self, target: &Vector3, up: &Vector3, camera: bool) {
        self.0.update(true, false);
        let at = Vector3::from(self.0.world.get().w_axis.truncate());
        let basis = Matrix4::default();
        if camera {
            basis.look_at(&at, target, up);
        } else {
            basis.look_at(target, &at, up);
        }
        if let Some(parent) = self.0.parent() {
            let inverse = Matrix4::default();
            inverse.extract_rotation(&parent.world);
            inverse.invert();
            basis.premultiply(&inverse);
        }
        self.0.orientation.set_from_rotation_matrix(&basis);
    }

    pub fn axis(&self, target: &Vector3, sign: f64) {
        self.0.update(true, false);
        target.set_raw(self.0.world.get().z_axis.truncate().normalize_or_zero() * sign);
    }

    pub fn rotate(&self, axis: &Vector3, angle: f64) {
        let rotation = Quaternion::default();
        rotation.set_from_axis_angle(axis, angle);
        self.0.orientation.multiply(&rotation);
    }

    pub fn transform(&self, target: &Vector3, inverse: bool) {
        self.0.update(true, false);
        let mut world = self.0.world.get();
        if inverse {
            world = world.inverse();
        }
        target.set_raw(world.transform_point3(target.get()));
    }
}

/// The Modelica view declares the crop convention once for every backend.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub fn perspective(projection: &Matrix4, inverse: &Matrix4, lens: &[f64], far: f64) -> Result<(), String> {
    let &[angle, aspect, near, zoom, _, _, width, height] = lens else {
        return Err("Expected four lens and four crop components".into());
    };
    if !(angle > 0. && angle < std::f64::consts::PI && far > near && near > 0.
        && aspect > 0. && zoom > 0. && width > 0. && height > 0.
        && far.is_finite() && lens.iter().all(|v| v.is_finite())) {
        return Err("Invalid perspective camera".into());
    }
    let mut y = [0.; frustum::Y_LEN];
    frustum::refresh_algebraics(0., &mut y, lens).map_err(|_| "ViewFrustum evaluation failed")?;
    let [left, right, top, bottom] = ["left", "right", "top", "bottom"]
        .map(|name| y[frustum::y_slot(name).expect("ViewFrustum output")]);
    projection.make_perspective(left, right, top, bottom, near, far);
    inverse.set_raw(projection.get().inverse());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn child_follows_parent_but_snapshot_remains_stable() {
        let a = SceneNode::new();
        let b = SceneNode::new();
        let c = SceneNode::new();
        a.attach(&b).unwrap();
        b.attach(&c).unwrap();
        assert!(c.attach(&a).is_err());
        let pos = c.position();
        let world = c.world();
        pos.set(1., 0., 0.);
        let snapshot = pos.clone();
        pos.set(2., 0., 0.);
        a.position().set(10., 0., 0.);
        b.rotate(&DVec3::Y.into(), std::f64::consts::FRAC_PI_2);
        a.update(false, true);
        assert!(world.get().w_axis.truncate().abs_diff_eq(DVec3::new(10., 0., -2.), 1e-10));
        assert_eq!(snapshot.get(), DVec3::X);
        a.attach(&c).unwrap();
        c.update(true, false);
        assert_eq!(world.get().w_axis.truncate(), DVec3::X * 12.);
        c.detach();
        c.update(true, false);
        assert_eq!(world.get().w_axis.truncate(), DVec3::X * 2.);
    }

    #[test]
    fn authored_matrix_and_camera_crop() {
        let camera = SceneNode::new();
        camera.automatic(false);
        camera.local().make_translation(3., 4., 5.);
        camera.update(true, false);
        let point = Vector3::from(DVec3::new(3., 4., 3.));
        camera.transform(&point, true);
        assert_eq!(point.get(), -2. * DVec3::Z);
        let projection = Matrix4::default();
        let inverse = Matrix4::default();
        let lens = [std::f64::consts::FRAC_PI_2, 2., 0.1, 1., 0.25, 0., 1., 1.];
        perspective(&projection, &inverse, &lens, 30.).unwrap();
        let pixel = projection.get().project_point3(point.get());
        assert!((pixel.x + 0.5).abs() < 1e-12);
        assert!(inverse.get().project_point3(pixel).abs_diff_eq(point.get(), 1e-12));
        assert!(perspective(&projection, &inverse, &lens, 0.01).is_err());
    }
}
