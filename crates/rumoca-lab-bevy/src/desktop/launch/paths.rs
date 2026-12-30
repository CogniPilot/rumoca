//! Reuse the meshes between samples. Modelica owns the local knot positions.
use super::{
    Catalog, Picker, Screen,
    live::{Runtime, relative_pose},
    view::{Subject, camera},
};
use bevy::{prelude::*, transform::helper::TransformHelper};
use rumoca_lab::paths::Set;

camera!(
    path_section,
    f32,
    [radius, ribbon],
    [halfWidth, halfDepth, sides, roughness]
);
camera!(
    path_segment,
    f32,
    [ax, ay, az, bx, by, bz],
    [cx, cy, cz, qw, qx, qy, span, visible]
);

struct Segment {
    entity: Entity,
    offset: usize,
    cross_section: Vec3,
}

impl Segment {
    fn pose(&self, root: Option<Transform>, points: &[f32]) -> Option<Transform> {
        let knots = points.get(self.offset..self.offset + 6)?;
        Some(root?.mul_transform(segment_pose(knots, self.cross_section)?))
    }
}

#[derive(Default)]
pub(super) struct Paths {
    owner: Option<Entity>,
    sets: &'static [Set],
    segments: Vec<Segment>,
}

fn material(rgb: u32, roughness: f32) -> StandardMaterial {
    let [_, r, g, b] = rgb.to_be_bytes();
    StandardMaterial {
        base_color: Color::srgb_u8(r, g, b),
        perceptual_roughness: roughness,
        ..default()
    }
}

fn section(set: &Set) -> (Mesh, Vec3, f32) {
    let profile = path_section::project(set.radius, f32::from(set.ribbon));
    let shape = if set.ribbon {
        Cuboid::new(2., 1., 2.).into()
    } else {
        Cylinder::new(1., 1.)
            .mesh()
            .resolution(profile.sides as u32)
            .build()
    };
    (
        shape,
        Vec3::new(profile.halfWidth, 1., profile.halfDepth),
        profile.roughness,
    )
}

impl Paths {
    fn bind(
        &mut self,
        commands: &mut Commands,
        meshes: &mut Assets<Mesh>,
        materials: &mut Assets<StandardMaterial>,
        sets: &'static [Set],
        owner: Entity,
    ) {
        if self.owner == Some(owner) && self.sets == sets {
            return;
        }
        for segment in self.segments.drain(..) {
            if let Ok(mut entity) = commands.get_entity(segment.entity) {
                entity.try_despawn();
            }
        }
        self.owner = Some(owner);
        self.sets = sets;
        let mut offset = 0;
        for set in sets {
            if !set.layer.is_empty() || !set.surface.is_empty() || !set.anchors.is_empty() {
                offset += set.width();
                continue;
            }
            let (shape, cross_section, roughness) = section(set);
            let mesh = meshes.add(shape);
            let colors = [set.color, set.alternate].map(|c| materials.add(material(c, roughness)));
            for i in 0..set.strips {
                for knot in 0..set.knots - 1 {
                    let entity = commands
                        .spawn((
                            ChildOf(owner),
                            Mesh3d(mesh.clone()),
                            MeshMaterial3d(colors[i % 2].clone()),
                            Visibility::Hidden,
                        ))
                        .id();
                    self.segments.push(Segment {
                        entity,
                        offset: offset + 3 * knot,
                        cross_section,
                    });
                }
                offset += 3 * set.knots;
            }
        }
    }
}

fn segment_pose(points: &[f32], mut scale: Vec3) -> Option<Transform> {
    let &[ax, ay, az, bx, by, bz] = points.first_chunk::<6>()?;
    if !points[..6].iter().all(|v| v.is_finite()) {
        return None;
    }
    let row = path_segment::project(ax, ay, az, bx, by, bz);
    if row.visible == 0. || !row.span.is_finite() {
        return None;
    }
    scale.y = row.span;
    Some(Transform {
        translation: rumoca_adapter_bevy::enu_vector([row.cx, row.cy, row.cz]),
        rotation: Quat::from_xyzw(row.qx, 0., -row.qy, row.qw),
        scale,
    })
}

/// The authored rig remains in place for link-only placements and while a
/// sailing session is loading. Only the local subject gets sampled paths.
#[derive(Component)]
pub(super) struct Fallback {
    visible: Visibility,
    replacement: Option<&'static Set>,
    anchors: Option<[Entity; 2]>,
}

pub(super) fn bind_fallbacks(
    mut commands: Commands,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    added: Query<(Entity, &Name, &Visibility), Added<Name>>,
    subject: Query<Entity, With<Subject>>,
    parents: Query<&ChildOf>,
    (children, names): (Query<&Children>, Query<&Name>),
) {
    if picker.screen != Screen::Running {
        return;
    }
    let Ok(owner) = subject.single() else { return };
    let item = &catalog.entities[picker.entity];
    let paths = item.panel.as_ref().map(|p| p.paths).unwrap_or_default();
    if paths.is_empty() && item.cables().is_empty() {
        return;
    }
    let find = |name: &str| {
        children
            .iter_descendants(owner)
            .find(|&e| names.get(e).is_ok_and(|node| node.as_str() == name))
    };
    for (entity, name, visible) in &added {
        let name = name.as_str();
        if name.is_empty() {
            continue;
        }
        let cable = item.cables().iter().find(|[line, _, _]| line == name);
        let replacement = paths
            .iter()
            .find(|set| set.replaces.split(',').any(|n| n == name));
        if (replacement.is_none() && cable.is_none())
            || !parents.iter_ancestors(entity).any(|e| e == owner)
        {
            continue;
        }
        let anchors = cable.and_then(|[_, a, b]| Some([find(a)?, find(b)?]));
        commands.entity(entity).insert(Fallback {
            visible: *visible,
            replacement,
            anchors,
        });
    }
}

fn cable_pose(start: Vec3, end: Vec3) -> Option<Transform> {
    // Imported cables span Y=0..1. The procedural cylinder is centered.
    let mut pose = segment_pose(
        &[start.x, -start.z, start.y, end.x, -end.z, end.y],
        Vec3::ONE,
    )?;
    pose.translation = start;
    Some(pose)
}

fn endpoints(helper: &TransformHelper, parent: Entity, anchors: [Entity; 2]) -> Option<Transform> {
    let inverse = helper
        .compute_global_transform(parent)
        .ok()?
        .affine()
        .inverse();
    let point = |id| {
        Some(inverse.transform_point3(helper.compute_global_transform(id).ok()?.translation()))
    };
    cable_pose(point(anchors[0])?, point(anchors[1])?)
}

fn active_paths(runtime: &Runtime) -> &'static [Set] {
    runtime
        .controls()
        .filter(|_| !runtime.points.is_empty())
        .map(|p| p.paths)
        .unwrap_or_default()
}

pub(super) fn move_fallbacks(
    runtime: Res<Runtime>,
    mut lines: Query<(Entity, &ChildOf, &Fallback, &mut Visibility)>,
    mut poses: ParamSet<(TransformHelper, Query<&mut Transform>)>,
) {
    let active = active_paths(&runtime);
    for (entity, parent, line, mut visible) in &mut lines {
        if line.replacement.is_some_and(|set| active.contains(set)) {
            visible.set_if_neq(Visibility::Hidden);
            continue;
        }
        visible.set_if_neq(line.visible);
        let Some(anchors) = line.anchors else {
            continue;
        };
        let Some(pose) = endpoints(&poses.p0(), parent.parent(), anchors) else {
            visible.set_if_neq(Visibility::Hidden);
            continue;
        };
        if let Ok(mut local) = poses.p1().get_mut(entity) {
            local.translation = pose.translation;
            local.rotation = pose.rotation;
            local.scale.y = pose.scale.y;
        }
    }
}

pub(super) fn update(
    mut commands: Commands,
    runtime: Res<Runtime>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
    mut paths: Local<Paths>,
    subject: Query<(Entity, &Transform), With<Subject>>,
    mut objects: Query<(&mut Transform, &mut Visibility), Without<Subject>>,
) {
    let Ok((owner, mount)) = subject.single() else {
        return;
    };
    let sets = active_paths(&runtime);
    paths.bind(&mut commands, &mut meshes, &mut materials, sets, owner);
    let root = runtime.body().map(|body| relative_pose(mount, body));
    for s in &paths.segments {
        let next = s.pose(root, &runtime.points);
        let Ok((mut pose, mut visible)) = objects.get_mut(s.entity) else {
            // Newly bound paths replace the authored lines in this very frame.
            if let Some(pose) = next {
                commands
                    .entity(s.entity)
                    .insert((pose, Visibility::Inherited));
            }
            continue;
        };
        if let Some(next) = next {
            pose.set_if_neq(next);
            visible.set_if_neq(Visibility::Inherited);
        } else {
            visible.set_if_neq(Visibility::Hidden);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::{catalog::Item, options::Options};
    use super::*;
    use clap::Parser;

    fn hobie() -> Item {
        let mut item: Item = serde_json::from_str(include_str!(
            "../../../../../modelica/packs/RumPakStd/Entities/Hobie16/model.json"
        ))
        .unwrap();
        item.panel = Some(rumoca_lab::Panel::for_entity("Hobie16").unwrap());
        item
    }

    #[test]
    fn sampled_rig_is_in_subject_space_and_keeps_the_committed_body_axes() {
        let item = hobie();
        let panel = item.panel.as_ref().unwrap();
        for [line, _, _] in item.cables() {
            assert!(
                panel
                    .paths
                    .iter()
                    .any(|set| set.replaces.split(',').any(|name| name == line))
            );
        }
        let body = Transform::from_xyz(100., -40., 3.).with_rotation(Quat::from_rotation_x(0.4));
        let mut mount = body;
        mount.rotation *= Quat::from_rotation_y(-std::f32::consts::FRAC_PI_2);
        let segment = Segment {
            entity: Entity::PLACEHOLDER,
            offset: 0,
            cross_section: Vec3::ONE,
        };
        let local = segment
            .pose(
                Some(relative_pose(&mount, body)),
                &[1., 2., 3., 4., -2., -1.],
            )
            .unwrap();
        let world = mount.mul_transform(local);
        let tip = body.transform_point(Vec3::new(4., -1., 2.));
        assert!(world.transform_point(Vec3::Y * 0.5).abs_diff_eq(tip, 1e-5));
    }

    #[test]
    fn link_only_placement_keeps_the_authored_cable_attached_to_the_moving_sail() {
        let mut app = App::new();
        let item = hobie();
        assert_eq!(item.cables().len(), 9);
        let [mesh, base, tip] = item.cables()[0].clone();
        app.insert_resource(Picker {
            screen: Screen::Running,
            entity: 0,
            ..default()
        })
        .insert_resource(Catalog {
            host: Options::parse_from(["bevy"]).host,
            entities: vec![item],
            worlds: vec![],
        })
        .init_resource::<Runtime>()
        .add_systems(Update, (bind_fallbacks, move_fallbacks).chain());
        let world = app.world_mut();
        let ship = world
            .spawn((
                Subject,
                Transform::from_xyz(6., 3., -2.).with_rotation(Quat::from_rotation_y(1.2)),
            ))
            .id();
        let local = Transform::from_xyz(0.4, -0.25, 0.);
        let mast = world.spawn((ChildOf(ship), local)).id();
        let line = world
            .spawn((
                Name::new(mesh.clone()),
                ChildOf(ship),
                Visibility::Inherited,
                Transform::from_scale(Vec3::new(2., 1., 4.)),
            ))
            .id();
        let other = world
            .spawn((Name::new(mesh), Visibility::Inherited, Transform::IDENTITY))
            .id();
        world.spawn((
            Name::new(base),
            ChildOf(ship),
            Transform::from_translation(Vec3::X),
        ));
        world.spawn((
            Name::new(tip),
            ChildOf(mast),
            Transform::from_translation(Vec3::Y),
        ));
        for angle in [0., 0.35, -0.72] {
            let pose = local.with_rotation(Quat::from_rotation_z(angle));
            *app.world_mut().get_mut::<Transform>(mast).unwrap() = pose;
            app.update();
            let line_pose = app.world().get::<Transform>(line).unwrap();
            assert!(line_pose.translation.abs_diff_eq(Vec3::X, 1e-5));
            assert!(
                line_pose
                    .transform_point(Vec3::Y)
                    .abs_diff_eq(pose.transform_point(Vec3::Y), 1e-5)
            );
            assert_eq!((line_pose.scale.x, line_pose.scale.z), (2., 4.));
            assert_eq!(
                app.world().get::<Visibility>(line),
                Some(&Visibility::Inherited)
            );
        }
        assert!(app.world().get::<Fallback>(other).is_none());
        assert_eq!(
            app.world()
                .get::<Fallback>(line)
                .unwrap()
                .replacement
                .unwrap()
                .path,
            "system.sheets"
        );
    }

    #[test]
    fn segment_in_body_axes_connects_both_knots() {
        let pose = segment_pose(&[1., 2., 3., 4., 2., -1.], Vec3::ONE).unwrap();
        assert!((pose.transform_point(-0.5 * Vec3::Y) - Vec3::new(1., 3., -2.)).length() < 1e-5);
        assert!((pose.transform_point(0.5 * Vec3::Y) - Vec3::new(4., -1., -2.)).length() < 1e-5);
        assert!(segment_pose(&[0.; 6], Vec3::ONE).is_none());
        assert!(segment_pose(&[0., 0., 0., 1e-6, 0., 0.], Vec3::ONE).is_none());
        assert!(segment_pose(&[f32::NAN; 6], Vec3::ONE).is_none());
    }

    #[test]
    fn ribbons_keep_their_width_when_a_line_is_paid_out() {
        let profile = path_section::project(0.01, 1.);
        assert!((profile.halfDepth - 0.0018).abs() < 1e-8);
        let section = Vec3::new(profile.halfWidth, 1., profile.halfDepth);
        for dx in [0., 0.003, -0.003] {
            let pose = segment_pose(&[1., 0., 0., 1. + dx, 0., -25.], section).unwrap();
            assert_eq!(pose.scale.x, section.x);
            assert_eq!(pose.scale.z, section.z);
            let end = Vec3::new(1. + dx, -25., 0.);
            assert!(pose.transform_point(-0.5 * Vec3::Y).distance(Vec3::X) < 1e-6);
            assert!(pose.transform_point(0.5 * Vec3::Y).distance(end) < 1e-6);
        }
    }
}
