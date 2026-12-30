//! Upright MIC IP fusion 9000i in millimetres. The base, pan yoke and lens
//! housing have separate glTF pivots. Local forward is +X and up is +Y.
use super::mesh::{Mesh, mesh_file};
use glam::Vec3;
use std::{f32::consts::TAU, io, path::Path};

const CAST: u32 = 0xedece7;
const EDGE: u32 = 0xd8d8d5;
const STEEL: u32 = 0x838589;
const SEAL: u32 = 0x2f3032;
const GLASS: u32 = 0x010d131b;
const HEAD: Vec3 = Vec3::new(0., 314., 0.);

pub(super) fn save(path: &Path) -> io::Result<()> {
    let mut mount = Mesh::default();
    let mut pan = Mesh::default();
    let mut tilt = Mesh::default();
    foot(&mut mount);
    yoke(&mut pan);
    housing(&mut tilt);
    optics(&mut tilt);
    wiper(&mut tilt);
    mesh_file(
        path,
        0.001,
        vec![
            ("Mount", Vec3::ZERO, mount),
            ("Pan", Vec3::Y * 137., pan),
            ("Tilt", HEAD, tilt),
        ],
    )
}

fn foot(m: &mut Mesh) {
    let axis = Vec3::Y;
    m.drum(CAST, [0., 4.5, 0.], axis, 59.5, 9.);
    m.lathe(
        EDGE,
        Vec3::ZERO,
        axis,
        &[
            (8., 59.),
            (10., 60.),
            (12., 58.),
            (12., 41.),
            (15., 40.),
            (27., 39.),
            (31., 36.),
            (31., 29.),
        ],
    );
    m.drum(STEEL, [0., 32., 0.], axis, 31., 5.);
    m.lathe(
        CAST,
        Vec3::ZERO,
        axis,
        &[
            (33., 28.),
            (37., 44.),
            (40., 49.),
            (47., 51.),
            (107., 52.),
            (116., 59.),
            (124., 59.),
            (126., 57.),
            (126., 45.),
        ],
    );
    m.drum(SEAL, [0., 127., 0.], axis, 57., 2.);
    for i in 0..8 {
        let (s, c) = (TAU * (i as f32 + 0.5) / 8.).sin_cos();
        let radial = Vec3::new(c, 0., s);
        let p = radial * 58. + axis * 118.;
        m.drum(STEEL, p.into(), radial, 4.6, 3.5);
        m.drum(SEAL, (p + radial * 1.8).into(), radial, 2.7, 0.7);
        if i % 2 == 0 {
            m.drum(STEEL, (radial * 51. + axis * 12.).into(), axis, 4.5, 1.);
        }
    }
}

fn arm_section(side: f32, y: f32, z: f32, w: f32, d: f32) -> Vec<Vec3> {
    let center = Vec3::new(0., y, z * side);
    (0..32)
        .map(|i| {
            let (s, c) = (TAU * i as f32 / 32.).sin_cos();
            let bevel = |v: f32| v.signum() * v.abs().powf(0.47);
            center + Vec3::new(w * bevel(c), 0., -d * bevel(s))
        })
        .collect()
}

fn yoke(m: &mut Mesh) {
    m.lathe(
        CAST,
        Vec3::ZERO,
        Vec3::Y,
        &[
            (128., 0.1),
            (128., 58.),
            (130., 59.),
            (152., 54.),
            (175., 52.),
            (181., 49.),
            (181., 0.1),
        ],
    );
    for side in [-1., 1.] {
        let rings: Vec<_> = [
            (130., 48., 26., 19.),
            (133., 51., 33., 24.),
            (151., 70., 35., 32.),
            (167., 91., 34., 28.),
            (176., 100., 33., 25.),
            (188., 107., 33., 22.),
            (206., 114., 32., 18.),
            (255., 130., 30., 17.),
            (268., 132., 30., 17.),
            (313., 132., 30., 17.),
            (321., 132., 28., 17.),
            (329., 132., 21., 16.),
            (335., 132., 12., 13.),
            (337., 132., 2., 5.),
            (337.2, 132., 0.1, 0.2),
        ]
        .into_iter()
        .map(|(y, z, w, d)| arm_section(side, y, z, w, d))
        .collect();
        m.loft(CAST, &rings);
        let axis = Vec3::Z * side;
        m.drum(SEAL, (HEAD + axis * 109.).into(), axis, 22., 13.);
        m.drum(EDGE, (HEAD + axis * 115.).into(), axis, 20., 14.);
        m.drum(CAST, (HEAD + axis * 147.).into(), axis, 15., 4.);
        m.drum(EDGE, (HEAD + axis * 149.).into(), axis, 13., 0.7);
    }
}

fn housing(m: &mut Mesh) {
    m.lathe(
        CAST,
        HEAD,
        Vec3::X,
        &[
            (-91., 0.1),
            (-90., 21.),
            (-86., 46.),
            (-79., 67.),
            (-71., 82.),
            (-61., 90.),
            (-39., 100.),
            (-19., 105.),
            (0., 107.),
            (14., 105.95),
            (30., 103.),
            (45., 97.),
            (56., 89.),
            (65., 75.),
            (68., 63.),
            (68., 1.),
        ],
    );
    m.lathe(
        EDGE,
        HEAD,
        Vec3::X,
        &[(63., 73.), (66., 73.), (68., 71.), (69., 70.), (69., 62.)],
    );
    m.drum(CAST, [68., 314., 0.], Vec3::X, 69.5, 3.);
    for y in [-71., 71.] {
        for z in [-71., 71.] {
            let axis = Vec3::new(0.64, y / 132., z / 132.).normalize();
            let point = HEAD + Vec3::new(37., y, z);
            m.drum(EDGE, point.into(), axis, 9., 9.);
            m.drum(STEEL, (point + axis * 4.4).into(), axis, 6.1, 2.);
            m.drum(SEAL, (point + axis * 5.4).into(), axis, 3.8, 0.5);
        }
    }
    let visor: Vec<_> = [
        (53., 82., 1.15),
        (67., 76., 1.),
        (80., 69., 0.87),
        (90., 65., 0.72),
    ]
    .into_iter()
    .map(|(x, r, angle)| {
        let mut edge = Vec::new();
        for i in 0..=32 {
            let a: f32 = (i as f32 / 16. - 1.) * angle;
            edge.push(HEAD + Vec3::new(x, a.cos() * r, a.sin() * r));
        }
        edge.extend((0..=32).rev().map(|i| {
            let a: f32 = (i as f32 / 16. - 1.) * angle;
            HEAD + Vec3::new(x - 2., a.cos() * (r - 5.), a.sin() * (r - 5.))
        }));
        edge
    })
    .collect();
    m.loft(CAST, &visor);
}

fn optics(m: &mut Mesh) {
    // The visible window is cropped at top and bottom. The infrared
    // window has a circular seal and a much darker front element.
    let eye = HEAD + Vec3::Z * 40.;
    let bezel: Vec<_> = [(67., 37.), (70., 37.), (72., 35.), (72., 31.), (70., 30.)]
        .into_iter()
        .map(|(x, r)| {
            (0..64)
                .map(|i| {
                    let (s, c) = (TAU * i as f32 / 64.).sin_cos();
                    let v = s * 0.23 + s.clamp(-0.76, 0.76) * 0.77;
                    eye + Vec3::new(x, r * v, -r * c)
                })
                .collect()
        })
        .collect();
    m.loft(SEAL, &bezel);
    for (z, r, paint) in [(40., 31., 0x191e26), (-35., 30., SEAL)] {
        m.drum(paint, [70., 314., z], Vec3::X, r, 2.6);
        m.drum(GLASS, [71.5, 314., z], Vec3::X, r - 2., 1.);
    }
    m.lathe(
        0x01374356,
        eye,
        Vec3::X,
        &[(72., 24.), (73., 23.), (73., 20.), (72.1, 19.)],
    );
    m.lathe(
        0x01223344,
        eye,
        Vec3::X,
        &[(71.5, 19.), (73., 16.), (74., 8.), (74., 2.)],
    );
    m.drum(GLASS, [74., 314., 40.], Vec3::X, 10., 0.6);
}

fn wiper(m: &mut Mesh) {
    m.drum(STEEL, [73., 357., 0.], Vec3::X, 7., 9.);
    m.drum(SEAL, [78., 357., 0.], Vec3::X, 4.3, 2.);
    let arm = Vec3::new(0., -0.27, -1.).normalize();
    m.drum(STEEL, [77., 349., -31.], arm, 3., 65.);
    m.drum(SEAL, [75., 346., -42.], arm, 3.7, 43.);
    m.drum(0x414346, [78., 340., -63.], Vec3::X, 4., 7.);
}
