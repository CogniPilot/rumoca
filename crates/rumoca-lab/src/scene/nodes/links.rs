//! Bind an articulated model once, then apply its absolute link poses in a
//! single traversal. The body keeps the authored mesh correction on its child.
use super::{Frame, Quaternion, SceneNode};
use glam::{DMat3, DMat4, DQuat, DVec3};
use std::rc::Rc;
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod direction {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/scene/generated/direction.rs"
    ));
}

// Resolve the three ENU basis directions once per hierarchy, outside the link loop.
fn scene_basis() -> DMat3 {
    let [east, north, up] = [DVec3::X, DVec3::Y, DVec3::Z].map(|axis| {
        let mut y = [0.; direction::Y_LEN];
        direction::refresh_algebraics(0., &mut y, &axis.to_array()).expect("scene basis");
        let component = |name| y[direction::y_slot(name).expect("scene axis")];
        DVec3::from_array(["x", "y", "z"].map(component))
    });
    DMat3::from_cols(east, north, up)
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct SceneLinks {
    root: Rc<Frame>,
    basis: DMat3,
    correction: DQuat,
    links: Vec<Rc<Frame>>,
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl SceneLinks {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new(body: &SceneNode, correction: &Quaternion) -> Self {
        Self {
            root: Rc::clone(&body.0),
            basis: scene_basis(),
            correction: correction.get(),
            links: Vec::new(),
        }
    }

    pub fn bind(&mut self, link: &SceneNode) {
        self.links.push(Rc::clone(&link.0));
    }

    /// Absolute ENU rows are supplied in model order, parent before child.
    /// Consecutive siblings can share the same world-to-local transform.
    pub fn pose(&self, values: &[f64]) -> Result<(), String> {
        let (rows, end) = values.as_chunks::<7>();
        if !end.is_empty() || rows.len() != self.links.len() + 1 {
            return Err("Expected a body pose followed by every link pose".into());
        }
        let scene = |[east, north, up, w, x, y, z]: [f64; 7]| {
            let position = self.basis * DVec3::new(east, north, up);
            let axis = self.basis * DVec3::new(x, y, z);
            (position, DQuat::from_vec4(axis.extend(w)))
        };
        let (position, orientation) = scene(rows[0]);
        self.root.position.set_raw(position);
        self.root.orientation.set_raw(orientation);
        let mut previous = None;
        let mut inverse = DMat4::IDENTITY;
        let mut rotation = DQuat::IDENTITY;
        for (link, &row) in self.links.iter().zip(&rows[1..]) {
            let frame = link.parent().ok_or("Detached model link")?;
            if previous.as_ref().is_none_or(|p| !Rc::ptr_eq(p, &frame)) {
                frame.update(true, false);
                inverse = frame.world.get().inverse();
                rotation = frame.world.rotation().conjugate();
                previous = Some(frame);
            }
            let (p, q) = scene(row);
            link.position.set_raw(inverse.transform_point3(p));
            link.orientation.set_raw(rotation * (q * self.correction));
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::f64::consts::FRAC_PI_2;

    #[test]
    fn scene_basis_preserves_handedness_and_survey_precision() {
        let basis = scene_basis();
        let at = DVec3::new(89_123_456.000_1, -0.26, 1.3);
        assert_eq!(basis.determinant(), 1.);
        assert_eq!(basis * at, DVec3::new(at.x, at.z, -at.y));
        assert_eq!(basis.transpose() * (basis * at), at);
    }

    #[test]
    fn nested_absolute_rows_respect_rotated_parents_and_sibling_origins() {
        let [body, mesh, arm, other, tip] = std::array::from_fn(|_| SceneNode::new());
        let correction = DQuat::from_rotation_x(-FRAC_PI_2);
        body.attach(&mesh).unwrap();
        mesh.orientation().set_raw(correction);
        mesh.scale().set(2., 2., 2.);
        mesh.attach(&arm).unwrap();
        mesh.attach(&other).unwrap();
        arm.attach(&tip).unwrap();
        let mut links = SceneLinks::new(&body, &correction.into());
        for node in [&arm, &other, &tip] {
            links.bind(node);
        }
        let h = std::f64::consts::FRAC_1_SQRT_2;
        let rows = [
            [25_000., 10., 12_000., h, 0., 0., h],
            [25_000., 12., 12_000., 1., 0., 0., 0.],
            [25_000., 8., 12_000., 1., 0., 0., 0.],
            [25_000.002, 12., 12_000., h, 0., h, 0.],
        ];
        links.pose(rows.as_flattened()).unwrap();
        body.update(false, true);
        assert!(arm.position().get().abs_diff_eq(DVec3::X, 1e-10));
        assert!(other.position().get().abs_diff_eq(-DVec3::X, 1e-10));
        let world = tip.world();
        let position = DVec3::new(25_000.002, 12_000., -12.);
        assert!(world.get().w_axis.truncate().abs_diff_eq(position, 1e-10));
        let expected = DQuat::from_rotation_z(-FRAC_PI_2) * correction;
        assert!(world.rotation().dot(expected).abs() > 1. - 1e-12);
        assert!(links.pose(&rows.as_flattened()[..27]).is_err());
        tip.detach();
        assert!(links.pose(rows.as_flattened()).is_err());
    }
}
