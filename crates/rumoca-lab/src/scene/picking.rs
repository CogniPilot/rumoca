//! Local geometry queries for visible controls, terrain support and impact marks.
use super::math::{Matrix4, Vector3};
use glam::{DVec3, Vec3};
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[derive(Clone, Copy)]
struct Face {
    vertices: [u32; 3],
    index: u32,
}

impl Face {
    fn points(self, positions: &[Vec3]) -> [Vec3; 3] {
        self.vertices.map(|index| positions[index as usize])
    }

    fn midpoint(self, positions: &[Vec3], axis: usize) -> f32 {
        let [a, b, c] = self.points(positions);
        (a[axis] + b[axis] + c[axis]) / 3.
    }
}

struct Ray {
    origin: DVec3,
    direction: DVec3,
    near: f64,
    side: u32,
}

struct Selection {
    face: Face,
    normal: DVec3,
    u: f64,
    v: f64,
}

struct Hit {
    distance: f64,
    selected: Option<Selection>,
}

impl Hit {
    fn test(&mut self, face: Face, positions: &[Vec3], ray: &Ray) {
        let [a, b, c] = face.points(positions).map(|p| p.as_dvec3());
        let (ab, ac) = (b - a, c - a);
        let p = ray.direction.cross(ac);
        let det = ab.dot(p);
        if det == 0. || (ray.side == 0 && det < 0.) || (ray.side == 1 && det > 0.) {
            return;
        }
        let to_origin = ray.origin - a;
        let u = to_origin.dot(p) / det;
        if !(0.0..=1.0).contains(&u) {
            return;
        }
        let q = to_origin.cross(ab);
        let v = ray.direction.dot(q) / det;
        if v < 0. || u + v > 1. {
            return;
        }
        let distance = ac.dot(q) / det;
        if !distance.is_finite() || distance < ray.near || distance > self.distance {
            return;
        }
        if distance == self.distance
            && self
                .selected
                .as_ref()
                .is_some_and(|s| s.face.index < face.index)
        {
            return;
        }
        self.distance = distance;
        self.selected = Some(Selection {
            face,
            normal: ab.cross(ac).normalize(),
            u,
            v,
        });
    }

    fn row(self, origin: DVec3, unit: DVec3) -> Vec<f64> {
        let Some(result) = self.selected else {
            return Vec::new();
        };
        let position = origin + unit * self.distance;
        let mut data = Vec::with_capacity(13);
        data.push(self.distance);
        data.extend(position.to_array());
        data.extend(result.normal.to_array());
        data.extend([f64::from(result.face.index), result.u, result.v]);
        data.extend(result.face.vertices.map(f64::from));
        data
    }
}

struct Node {
    min: Vec3,
    max: Vec3,
    split: Option<(usize, Box<[Node; 2]>)>,
}

impl Node {
    fn build(positions: &[Vec3], faces: &mut [Face]) -> Self {
        let mut min = Vec3::splat(f32::INFINITY);
        let mut max = Vec3::splat(f32::NEG_INFINITY);
        for point in faces.iter().flat_map(|face| face.points(positions)) {
            min = min.min(point);
            max = max.max(point);
        }
        let split = if faces.len() > 8 {
            let axis = (max - min).max_position();
            let middle = faces.len() / 2;
            faces.select_nth_unstable_by(middle, |a, b| {
                a.midpoint(positions, axis)
                    .total_cmp(&b.midpoint(positions, axis))
                    .then(a.index.cmp(&b.index))
            });
            let (first, last) = faces.split_at_mut(middle);
            Some((
                axis,
                Box::new([Self::build(positions, first), Self::build(positions, last)]),
            ))
        } else {
            None
        };
        Self { min, max, split }
    }

    fn intersects(&self, ray: &Ray, mut far: f64) -> bool {
        let mut near = ray.near;
        for axis in 0..3 {
            let low = f64::from(self.min[axis]) - ray.origin[axis];
            let high = f64::from(self.max[axis]) - ray.origin[axis];
            let direction = ray.direction[axis];
            if direction == 0. {
                if low > 0. || high < 0. {
                    return false;
                }
                continue;
            }
            let (a, b) = (low / direction, high / direction);
            near = near.max(a.min(b));
            far = far.min(a.max(b));
            if near > far {
                return false;
            }
        }
        true
    }

    fn visit(&self, positions: &[Vec3], faces: &[Face], ray: &Ray, best: &mut Hit) {
        if !self.intersects(ray, best.distance) {
            return;
        }
        let Some((axis, children)) = &self.split else {
            for &face in faces {
                best.test(face, positions, ray);
            }
            return;
        };
        let (left, right) = faces.split_at(faces.len() / 2);
        let halves = [left, right];
        let first = usize::from(ray.direction[*axis] < 0.);
        for i in [first, 1 - first] {
            children[i].visit(positions, halves[i], ray, best);
        }
    }
}

/// Build one search tree per local geometry version. World motion does not
/// invalidate it because each query transforms its ray into mesh coordinates.
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct PickMesh {
    positions: Vec<Vec3>,
    faces: Vec<Face>,
    root: Node,
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl PickMesh {
    /// Empty indices mean consecutive triples of XYZ positions.
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new(positions: &[f32], indices: &[u32]) -> Result<Self, String> {
        if !positions.len().is_multiple_of(3) || !positions.iter().all(|x| x.is_finite()) {
            return Err("Expected finite XYZ positions".into());
        }
        let positions: Vec<_> = positions.chunks_exact(3).map(Vec3::from_slice).collect();
        let count = if indices.is_empty() {
            positions.len()
        } else {
            indices.len()
        };
        if !count.is_multiple_of(3) || indices.iter().any(|&i| i as usize >= positions.len()) {
            return Err("Invalid triangle indices".into());
        }
        let mut faces: Vec<_> = (0..count / 3)
            .map(|index| {
                let start = index * 3;
                let vertices = std::array::from_fn(|i| {
                    indices
                        .get(start + i)
                        .copied()
                        .unwrap_or((start + i) as u32)
                });
                Face {
                    vertices,
                    index: index as u32,
                }
            })
            .collect();
        let root = Node::build(&positions, &mut faces);
        Ok(Self {
            positions,
            faces,
            root,
        })
    }

    /// Side 0 selects the front, 1 the back and 2 both. A miss returns an
    /// empty array. A hit contains distance, world XYZ, local face normal XYZ,
    /// face index, weights of vertices 1 and 2, then the three vertex indices.
    pub fn hit(
        &self,
        origin: &Vector3,
        direction: &Vector3,
        world: &Matrix4,
        side: u32,
        near: f64,
        far: f64,
    ) -> Vec<f64> {
        let Some(unit) = direction.get().try_normalize() else {
            return Vec::new();
        };
        let m = world.get();
        if !origin.get().is_finite()
            || !m.is_finite()
            || m.determinant() == 0.
            || side > 2
            || !near.is_finite()
            || far.is_nan()
            || far < near
        {
            return Vec::new();
        }
        let inverse = m.inverse();
        // Keep the inverse scale in the local direction. Its ray parameter
        // remains world distance even under nonuniform scaling.
        let ray = Ray {
            origin: inverse.transform_point3(origin.get()),
            direction: inverse.transform_vector3(unit),
            near: near.max(0.),
            side,
        };
        let mut best = Hit {
            distance: far,
            selected: None,
        };
        self.root
            .visit(&self.positions, &self.faces, &ray, &mut best);
        best.row(origin.get(), unit)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::scene::primitives::plane;
    use glam::{DMat4, DQuat};

    #[test]
    fn cockpit_barycentrics_recover_the_uv_of_an_indexed_button() {
        let panel = plane(Some(2.), Some(2.), Some(5), Some(4));
        let pick = PickMesh::new(&panel.positions(), &panel.indices()).unwrap();
        let uv = panel.uv();
        let origin = DVec3::new(0.36, 0.18, 4.).into();
        let hit = pick.hit(&origin, &DVec3::NEG_Z.into(), &Matrix4::new(), 0, 0., 10.);
        assert_eq!(hit.len(), 13);
        let (u, v) = (hit[8], hit[9]);
        let y = |index: usize| f64::from(uv[2 * hit[index] as usize + 1]);
        let button_y = (1. - u - v) * y(10) + u * y(11) + v * y(12);
        assert!((button_y - 0.59).abs() < 1e-6);
        let start = 3 * hit[7] as usize;
        assert_eq!(
            &panel.indices()[start..start + 3],
            &[hit[10] as u32, hit[11] as u32, hit[12] as u32]
        );
    }

    #[test]
    fn terrain_height_survives_world_scale_camera_range_and_parallel_slabs() {
        let terrain = plane(Some(10.), Some(10.), Some(32), Some(32));
        let pick = PickMesh::new(&terrain.positions(), &terrain.indices()).unwrap();
        let world = DMat4::from_scale_rotation_translation(
            DVec3::new(2., 0.5, 3.),
            DQuat::from_rotation_x(-std::f64::consts::FRAC_PI_2),
            DVec3::new(16_000_000.25, 7., 0.),
        )
        .into();
        let origin = DVec3::new(16_000_000.25, 507., 0.).into();
        let ray = (DVec3::NEG_Y * 4.).into();
        let hit = pick.hit(&origin, &ray, &world, 0, 0., f64::INFINITY);
        assert!((hit[0] - 500.).abs() < 1e-8);
        assert!((hit[2] - 7.).abs() < 1e-8);
        assert_eq!(&hit[4..7], &[0., 0., 1.]);
        assert!(pick.hit(&origin, &ray, &world, 0, 0., 499.).is_empty());
        assert!(pick.hit(&origin, &ray, &world, 0, 501., 600.).is_empty());
    }

    #[test]
    fn impact_marks_keep_local_face_orientation_and_nearest_surface() {
        let mesh = PickMesh::new(
            &[
                -1., -1., 0., 1., -1., 0., 0., 1., 0., -1., -1., 2., 1., -1., 2., 0., 1., 2.,
            ],
            &[],
        )
        .unwrap();
        let origin = DVec3::new(0., 0., -1.).into();
        let ray = DVec3::Z.into();
        let matrix = Matrix4::new();
        assert!(mesh.hit(&origin, &ray, &matrix, 0, 0., 10.).is_empty());
        for side in [1, 2] {
            let hit = mesh.hit(&origin, &ray, &matrix, side, 0., 10.);
            assert_eq!(hit[0], 1.);
            assert_eq!(&hit[4..8], &[0., 0., 1., 0.]);
            let cut = mesh.hit(&origin, &ray, &matrix, side, 1.5, 10.);
            assert_eq!(cut[0], 3.);
            assert_eq!(cut[7], 1.);
        }
        matrix.make_scale(0., 1., 1.);
        assert!(mesh.hit(&origin, &ray, &matrix, 2, 0., 10.).is_empty());
    }

    #[test]
    fn invalid_mesh_data_is_rejected_before_queries() {
        assert!(PickMesh::new(&[1., 0.], &[]).is_err());
        assert!(PickMesh::new(&[f32::NAN, 0., 0.], &[]).is_err());
        assert!(PickMesh::new(&[0.; 9], &[0, 1, 3]).is_err());
    }
}
