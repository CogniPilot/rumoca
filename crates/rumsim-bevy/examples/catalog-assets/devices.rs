use super::mesh::Mesh;
use bevy::math::Vec3;

const BODY: u32 = 0x323a43;
const METAL: u32 = 0xc9ced1;
const TRIM: u32 = 0x657077;
const WINDOW: u32 = 0x121923;
const GLASS: u32 = 0x244568;

// Dimensions in mm. The optical origin faces local +X, with right at +Z.
fn lens(m: &mut Mesh, face: f32, y: f32, z: f32, radius: f32) {
    for (paint, offset, r) in [
        (TRIM, 0.1, 1.),
        (WINDOW, 0.21, 0.88),
        (GLASS, 0.32, 0.62),
        (WINDOW, 0.43, 0.35),
    ] {
        m.drum(paint, [face + offset, y, z], Vec3::X, radius * r, 0.12);
    }
    m.drum(
        0x8cbaba,
        [face + 0.52, y + 0.26 * radius, z - 0.26 * radius],
        Vec3::X,
        radius * 0.09,
        0.12,
    );
}
fn strip(m: &mut Mesh, coat: u32, width: f32, height: f32, face: f32, depth: f32) {
    let x = face - depth * 0.5;
    m.block(coat, [x, 0., 0.], [depth, height, width - height]);
    for side in [-1., 1.] {
        m.drum(
            coat,
            [x, 0., side * (width - height) * 0.5],
            Vec3::X,
            height * 0.5,
            depth,
        );
    }
}
pub(super) fn depth_camera([w, h, d]: [f32; 3], baseline: f32) -> Mesh {
    let mut m = Mesh::default();
    strip(&mut m, METAL, w, h, -1., d - 1.);
    strip(&mut m, TRIM, w - 1.5, h - 1.5, -0.5, 0.55);
    strip(&mut m, WINDOW, w - 3., h - 3., 0., 0.55);
    let half = baseline * 0.5;
    for z in [-half, half] {
        lens(&mut m, 0., 0., z, 4.7);
        m.drum(TRIM, [-d - 0.2, 0., z], Vec3::X, 2.8, 0.48);
        m.drum(WINDOW, [-d - 0.5, 0., z], Vec3::X, 1.55, 0.2);
    }
    lens(
        &mut m,
        0.,
        0.,
        if w > 100. { 25. } else { half + 10.5 },
        3.65,
    );
    m.block(BODY, [0.09, 0., -6.], [0.2, 8., 10.]);
    m.block(GLASS, [0.20, 0., -6.], [0.1, 4.5, 7.]);
    m.drum(0x65e5c0, [0.15, 0., 6.], Vec3::X, 0.82, 0.25);
    m.block(BODY, [-d - 0.1, 0., 0.], [0.6, 5., 10.]);
    m.drum(TRIM, [-0.53 * d, -h / 2., 0.], Vec3::Y, 3., 0.6);
    m
}
pub(super) fn lidar() -> Mesh {
    let mut m = Mesh::default();
    for (paint, y, r, h) in [
        (BODY, 3., 31., 6.),
        (TRIM, 9., 32.5, 6.),
        (BODY, 15., 31., 6.),
        (WINDOW, 33., 29.5, 30.),
        (TRIM, 49., 30., 2.),
        (BODY, 54., 32., 8.),
        (WINDOW, 59., 29., 2.),
    ] {
        m.drum(paint, [0., y, 0.], Vec3::Y, r, h);
    }
    for x in [-24., 24.] {
        for z in [-24., 24.] {
            m.drum(TRIM, [x, 3., z], Vec3::Y, 6., 6.);
            m.drum(WINDOW, [x, 6., z], Vec3::Y, 2.5, 0.3);
        }
    }
    m.block(0x20c8ba, [31., 15., 0.], [0.4, 2., 5.]);
    m
}
pub(super) fn turret() -> Mesh {
    let mut m = Mesh::default();
    for (y, r, h, paint) in [
        (14., 84., 28., METAL),
        (31., 72., 8., TRIM),
        (63., 80., 56., METAL),
        (95., 72., 10., BODY),
        (119., 84., 38., METAL),
    ] {
        m.drum(paint, [0., y, 0.], Vec3::Y, r, h);
    }
    m.block(METAL, [0., 130., 0.], [136., 55., 251.]);
    for z in [-121., 121.] {
        m.block(METAL, [0., 214., z], [146., 174., 40.]);
        m.drum(METAL, [0., 300., z], Vec3::Z, 73., 40.);
        m.drum(TRIM, [0., 300., z.signum() * 119.], Vec3::Z, 54., 60.);
        m.drum(METAL, [0., 300., z.signum() * 142.], Vec3::Z, 46., 16.);
    }
    m.drum(METAL, [0., 300., 0.], Vec3::Z, 90.5, 180.);
    m.block(METAL, [32., 300., 0.], [110., 153., 180.]);
    m.block(BODY, [87., 300., 0.], [5., 132., 167.]);
    m.block(METAL, [32., 391., 0.], [130., 16., 177.]);
    lens(&mut m, 90., 300., -37., 37.);
    lens(&mut m, 90., 300., 44., 28.);
    m.block(TRIM, [77., 410., 0.], [21., 21., 167.]);
    m
}
