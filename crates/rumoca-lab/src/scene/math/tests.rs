use super::*;
use glam::{DMat4, DQuat, DVec3};
use std::f64::consts::{FRAC_PI_2, PI};

fn point(x: f64, y: f64, z: f64) -> Vector3 {
    DVec3::new(x, y, z).into()
}

#[test]
fn enu_to_scene_and_back_preserve_precise_offsets() {
    let q = Quaternion::default();
    q.set_from_axis_angle(&DVec3::X.into(), -FRAC_PI_2);
    let offset = point(80_000_000.000_123, 2., 3.);
    let original = offset.clone();
    offset.apply_quaternion(&q);
    assert!(
        offset
            .get()
            .abs_diff_eq(DVec3::new(original.x(), 3., -2.), 1e-12)
    );
    q.invert();
    offset.apply_quaternion(&q);
    assert!(offset.get().abs_diff_eq(original.get(), 1e-12));
    assert_eq!(offset.x(), 80_000_000.000_123);
}

#[test]
fn intrinsic_euler_orders_rotate_around_named_axes() {
    let xyz = [0.39, -0.58, 0.82];
    let axes = [
        DQuat::from_rotation_x(xyz[0]),
        DQuat::from_rotation_y(xyz[1]),
        DQuat::from_rotation_z(xyz[2]),
    ];
    for name in ["XYZ", "YZX", "ZXY", "XZY", "YXZ", "ZYX"] {
        let expected = name
            .bytes()
            .fold(DQuat::IDENTITY, |q, c| q * axes[(c - b'X') as usize]);
        let q = Quaternion::default();
        q.set_from_euler(xyz[0], xyz[1], xyz[2], Some(name.into()));
        let angles = Vector3::default();
        angles.set_from_quaternion(&q, Some(name.into()));
        assert!(q.get().abs_diff_eq(expected, 1e-12));
        assert!(angles.get().abs_diff_eq(DVec3::from_array(xyz), 1e-12));
    }
}

#[test]
fn angular_motion_uses_the_shorter_arc_across_a_quaternion_sign_change() {
    let q = Quaternion::from(DQuat::from_rotation_z(0.5));
    let reversed = Quaternion::from(-q.get());
    let turned = Quaternion::from(-DQuat::from_rotation_z(0.6));
    assert!(q.angle_to(&reversed) < 1e-7);
    assert!((q.angle_to(&turned) - 0.1).abs() < 1e-12);
}

#[test]
fn local_basis_uses_columns_and_preserves_axis_scale() {
    let frame = Matrix4::new();
    frame.make_translation(2., 4., 6.);
    frame.make_basis(&point(0., 2., 0.), &point(-1., 0., 0.), &point(0., 0., 3.));
    let p = point(4., 5., 6.);
    p.apply_matrix4(&frame);
    assert_eq!(p.get(), DVec3::new(-5., 8., 18.));
}

#[test]
fn matrix_composition_decomposition_and_inversion_allow_operand_aliases() {
    let world = Matrix4::new();
    let q = Quaternion::default();
    q.set_from_euler(0.41, 0.13, 1.05, None);
    world.compose(&point(1., -2., 3.), &q, &point(-0.25, 2., 3.));
    let (position, rotation, scale) = (
        Vector3::default(),
        Quaternion::default(),
        Vector3::default(),
    );
    world.decompose(&position, &rotation, &scale);
    assert!(position.get().abs_diff_eq(DVec3::new(1., -2., 3.), 1e-12));
    assert!(scale.get().abs_diff_eq(DVec3::new(-0.25, 2., 3.), 1e-12));
    assert!(rotation.dot(&q).abs() > 1. - 1e-12);
    let inverse = world.clone();
    inverse.invert();
    world.multiply_matrices(&world, &inverse);
    assert!(world.get().abs_diff_eq(DMat4::IDENTITY, 1e-12));
}

#[test]
fn surface_normals_remain_perpendicular_under_nonuniform_scale() {
    let m = Matrix4::new();
    m.make_scale(3., 2., 0.5);
    let n = Matrix3::new();
    n.get_normal_matrix(&m);
    let tangent = point(1., 0., 1.);
    tangent.transform_direction(&m);
    let normal = point(1., 0., -1.);
    normal.apply_normal_matrix(&n);
    assert!(normal.dot(&tangent).abs() < 1e-12);
    assert!((normal.length() - 1.).abs() < 1e-12);
    m.make_scale(1., 0., 1.);
    n.get_normal_matrix(&m);
    normal.apply_normal_matrix(&n);
    assert_eq!(normal.get(), DVec3::ZERO);
}

#[test]
fn bounds_use_affine_extents_and_conservative_sphere_radius() {
    let cube = Box3::new();
    assert!(cube.is_empty());
    cube.set_from_array(&[-1., -1., -1., 1., 1., 1.]);
    let sphere = Sphere::new();
    cube.get_bounding_sphere(&sphere);
    let m = Matrix4::new();
    m.compose(
        &point(2., 3., -5.),
        &DQuat::from_rotation_z(FRAC_PI_2).into(),
        &point(-3., 2., 1.),
    );
    cube.apply_matrix4(&m);
    sphere.apply_matrix4(&m);
    assert!(cube.min().get().abs_diff_eq(DVec3::new(0., 0., -6.), 1e-12));
    assert!(cube.max().get().abs_diff_eq(DVec3::new(4., 6., -4.), 1e-12));
    assert!((sphere.radius() - 3. * 3_f64.sqrt()).abs() < 1e-12);
    assert!(sphere.contains_point(&cube.max()));
}

#[test]
fn projection_culls_behind_camera_and_across_near_and_far_planes() {
    let projection = Matrix4::new();
    projection.make_perspective(-1., 1., 1., -1., 1., 10.);
    let frustum = Frustum::new();
    frustum.set_from_projection_matrix(&projection);
    let sphere = Sphere::new();
    sphere.set(&Vector3::default(), 0.25);
    let world = Matrix4::new();
    for (z, visible) in [
        (1., false),
        (-0.5, false),
        (-0.9, true),
        (-9., true),
        (-10.5, false),
    ] {
        world.make_translation(0., 0., z);
        assert_eq!(
            frustum.intersects_transformed_sphere(&sphere, &world),
            visible
        );
    }
    let cube = Box3::new();
    cube.set(&point(-1., -1., -4.), &point(1., 1., -2.));
    assert!(frustum.intersects_box(&cube));
    world.make_rotation_x(PI);
    cube.apply_matrix4(&world);
    assert!(!frustum.intersects_box(&cube));
}

#[test]
fn look_at_cameras_keep_a_finite_basis_for_vertical_views() {
    let m = Matrix4::new();
    m.look_at(&DVec3::Y.into(), &Vector3::default(), &DVec3::Y.into());
    assert!((m.determinant() - 1.).abs() < 1e-12);
    assert!(m.get().is_finite());
    assert_eq!(m.get().z_axis.truncate(), DVec3::Y);
}

#[test]
fn scalar_colors_round_trip_srgb_without_gamma_on_linear_rgb() {
    let c = Color::new(Some(0x80a0ff as f64), None, None);
    assert!((c.r() - 0.21586050011389926).abs() < 1e-12);
    assert_eq!(c.get_hex(), 0x80a0ff);
    c.set_rgb(0.5, 0.2, 0.);
    assert_eq!(c.get_hex(), 0xbc7c00);
}

#[test]
fn selection_bounds_grow_around_points_without_moving_the_center() {
    let bounds = Box3::new();
    let center = Vector3::default();
    let size = Vector3::default();
    bounds.expand_by_point(&point(4., -2., 8.));
    bounds.expand_by_point(&point(-2., 4., 6.));
    bounds.expand_by_scalar(0.5);
    bounds.get_center(&center);
    bounds.get_size(&size);
    assert_eq!(center.get(), DVec3::new(1., 1., 7.));
    assert_eq!(size.get(), DVec3::new(7., 7., 3.));
}

#[test]
fn camera_basis_and_position_survive_translation_and_direction_extraction() {
    let turn = Matrix4::new();
    turn.make_rotation_y(FRAC_PI_2);
    turn.set_position(&point(4., 5., -6.));
    let axis = Vector3::default();
    axis.set_from_matrix_column(&turn, 2);
    assert!(axis.get().abs_diff_eq(DVec3::X, 1e-12));
    let origin = Vector3::default();
    origin.set_from_matrix_position(&turn);
    assert_eq!(origin.get(), DVec3::new(4., 5., -6.));
    let basis = Matrix3::new();
    basis.set_from_matrix4(&turn);
    let forward = point(0., 0., 1.);
    forward.apply_matrix3(&basis);
    assert!(forward.get().abs_diff_eq(axis.get(), 1e-12));
    turn.make_scale(-1., 2., 4.);
    assert_eq!(turn.get_max_scale_on_axis(), 4.);
}

#[test]
fn projectile_alignment_matches_the_corresponding_rotation_of_a_basis_axis() {
    let rotation = Quaternion::default();
    let heading = point(1., 0., 0.);
    let up = point(0., 0., 1.);
    heading.apply_axis_angle(&up, FRAC_PI_2);
    assert!(heading.get().abs_diff_eq(DVec3::Y, 1e-12));
    rotation.set_from_unit_vectors(&point(1., 0., 0.), &heading);
    let aligned = Matrix4::new();
    aligned.make_rotation_from_quaternion(&rotation);
    let expected = Matrix4::new();
    expected.make_rotation_z(FRAC_PI_2);
    assert!(aligned.get().abs_diff_eq(expected.get(), 1e-12));
}
