//! Bind vertex streams to a private mesh and fittings to named glTF nodes.
//! Positions use the same committed body frame as the inspection layer.
use super::{
    Catalog, Picker, Screen,
    live::Runtime,
    view::{Subject, camera},
};
use bevy::prelude::*;

camera!(path_pin, f32, [command, normSquared], [visible, orient]);
camera!(
    path_axes,
    f32,
    [ax, ay, az, bx, by, bz],
    [yx, yy, yz, zx, zy, zz, valid]
);

#[derive(Component)]
pub(super) struct Pin {
    point: usize,
    stride: usize,
    gate: Option<usize>,
}
#[derive(Component)]
pub(super) struct Surface {
    offset: usize,
    count: usize,
}

pub(super) fn bind(
    mut commands: Commands,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    added: Query<(Entity, &Name), Added<Name>>,
    subject: Query<(), With<Subject>>,
    parents: Query<&ChildOf>,
    children: Query<&Children>,
    meshes: Query<&Mesh3d>,
    mut assets: ResMut<Assets<Mesh>>,
) {
    if picker.screen != Screen::Running {
        return;
    }
    let Some(panel) = &catalog.entities[picker.entity].panel else {
        return;
    };
    let mut offset = 0;
    for set in panel.paths {
        let count = set.knots * set.strips;
        if !set.anchors.is_empty() || !set.surface.is_empty() {
            for (node, name) in &added {
                let anchor = set.anchors.split(',').position(|s| s == name.as_str());
                if anchor.is_none() && name.as_str() != set.surface {
                    continue;
                }
                if !parents.iter_ancestors(node).any(|p| subject.contains(p)) {
                    continue;
                }
                if let Some(i) = anchor {
                    let stride = match set.layout {
                        "axes" => 9,
                        "frames" => 6,
                        _ => 3,
                    };
                    commands.entity(node).insert(Pin {
                        point: offset + stride * i,
                        stride,
                        gate: (!set.anchor_gate.is_empty()).then_some(offset + count * 3),
                    });
                } else if let Some((id, mesh)) = std::iter::once(node)
                    .chain(children.iter_descendants(node))
                    .find_map(|e| Some((e, assets.get(&meshes.get(e).ok()?.0)?.clone())))
                {
                    if mesh.count_vertices() == count {
                        let handle = assets.add(mesh);
                        commands
                            .entity(id)
                            .insert((Surface { offset, count }, Mesh3d(handle)));
                    } else {
                        warn!(
                            "Vertex stream {} expects {} points, got {}",
                            name,
                            count,
                            mesh.count_vertices()
                        );
                    }
                }
            }
        }
        offset += set.width();
    }
}

fn flu(point: &[f32]) -> Vec3 {
    rumoca_adapter_bevy::enu_vector([point[0], point[1], point[2]])
}

fn fitting_rotation(x: Vec3, guide: Vec3) -> Option<Quat> {
    let x = x.try_normalize()?;
    let y = guide.try_normalize()?;
    let axes = path_axes::project(x.x, x.y, x.z, y.x, y.y, y.z);
    (axes.valid > 0.).then(|| {
        let y = Vec3::new(axes.yx, axes.yy, axes.yz);
        let z = Vec3::new(axes.zx, axes.zy, axes.zz);
        Quat::from_mat3(&Mat3::from_cols(x, y, z))
    })
}

pub(super) fn move_pins(
    runtime: Res<Runtime>,
    parents: Query<&ChildOf>,
    locals: Query<&Transform, Without<Pin>>,
    mut pins: Query<(Entity, &Pin, &mut Transform, &mut Visibility)>,
) {
    let Some(root) = runtime.body() else { return };
    for (entity, pin, mut local, mut visibility) in &mut pins {
        if let Some(value) = pin.gate.and_then(|i| runtime.points.get(i)) {
            visibility.set_if_neq(if path_pin::project(*value, 0.).visible > 0. {
                Visibility::Inherited
            } else {
                Visibility::Hidden
            });
        }
        let Some(point) = runtime.points.get(pin.point..pin.point + 3) else {
            continue;
        };
        let mut frame = GlobalTransform::IDENTITY;
        for parent in parents.iter_ancestors(entity) {
            if let Ok(pose) = locals.get(parent) {
                frame = GlobalTransform::from(*pose) * frame;
            }
        }
        let to_parent = frame.affine().inverse() * root.compute_affine();
        local.translation = to_parent.transform_point3(flu(point));
        if pin.stride == 6
            && let Some(direction) = runtime.points.get(pin.point + 3..pin.point + 6)
            && path_pin::project(1., flu(direction).length_squared()).orient > 0.
            && let Some(axis) = to_parent.transform_vector3(flu(direction)).try_normalize()
        {
            local.rotation = Quat::from_rotation_arc(Vec3::Z, axis);
        } else if pin.stride == 9
            && let Some(axes) = runtime.points.get(pin.point + 3..pin.point + 9)
            && let Some(rotation) = fitting_rotation(
                to_parent.transform_vector3(flu(axes)),
                to_parent.transform_vector3(flu(&axes[3..])),
            )
        {
            local.rotation = rotation;
        }
    }
}

pub(super) fn deform(
    runtime: Res<Runtime>,
    surfaces: Query<(&Surface, &Mesh3d, &GlobalTransform)>,
    mut assets: ResMut<Assets<Mesh>>,
    mut edits: ResMut<rumoca_lab_bevy::renderer::MeshEdits>,
) {
    let Some(root) = runtime.body() else { return };
    for (s, mesh, frame) in &surfaces {
        let Some(points) = runtime.points.get(s.offset..s.offset + 3 * s.count) else {
            continue;
        };
        let Some(mut asset) = assets.get_mut(&mesh.0) else {
            continue;
        };
        let Some(bevy::mesh::VertexAttributeValues::Float32x3(dest)) =
            asset.attribute_mut(Mesh::ATTRIBUTE_POSITION)
        else {
            continue;
        };
        let local = frame.affine().inverse() * root.compute_affine();
        for (p, row) in dest.iter_mut().zip(points.chunks_exact(3)) {
            *p = local.transform_point3(flu(row)).to_array();
        }
        asset.compute_normals();
        edits.changed(mesh);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nearly_parallel_attachment_axes_preserve_the_previous_orientation() {
        assert!(fitting_rotation(Vec3::ZERO, Vec3::Y).is_none());
        assert!(fitting_rotation(Vec3::X, Vec3::X + 5e-7 * Vec3::Y).is_none());
        let rotation = fitting_rotation(Vec3::Y * 2., Vec3::Y + Vec3::Z * 3.).unwrap();
        assert!((rotation * Vec3::X).distance(Vec3::Y) < 1e-6);
        assert!((rotation * Vec3::Y).distance(Vec3::Z) < 1e-6);
        assert!((rotation * Vec3::Z).distance(Vec3::X) < 1e-6);
        let hidden = path_pin::project(0., 1.);
        assert_eq!((hidden.visible, hidden.orient), (0., 1.));
        let stationary = path_pin::project(1., 0.);
        assert_eq!((stationary.visible, stationary.orient), (1., 0.));
    }
}
