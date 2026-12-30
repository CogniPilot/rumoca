//! Index inertial point sources once, independently of the observer's attitude.
//! A texel stores the range of candidate stars for a cone on one cube face.
//! Angular offsets are resolved from the original directions at camera resolution.
use super::star;
use std::ops::RangeInclusive;

const SIDE: usize = 128;
const CELLS: usize = 6 * SIDE * SIDE;
const WIDTH: usize = 1024;
const MARGIN: f32 = 0.012;
const RECORD_BYTES: usize = 7 * 4;
type Texel = [f32; 4];

pub struct StarField {
    pub texels: Vec<Texel>,
}

impl StarField {
    pub const WIDTH: usize = WIDTH;

    pub fn from_hipparcos(bytes: &[u8], utc: f64) -> Option<Self> {
        if bytes.len() != RECORD_BYTES * 25723 || !utc.is_finite() {
            return None;
        }
        let year = 2000. + (utc - 946_728_000.) / 31_557_600.;
        let mut cells = vec![Vec::new(); CELLS];
        let mut texels = vec![[0.; 4]; CELLS];
        for row in bytes.chunks_exact(RECORD_BYTES) {
            let [position, color] = source(row, year)?;
            insert(&mut cells, position, texels.len() as f32);
            texels.extend([position, color]);
        }
        for (id, cell) in cells.into_iter().enumerate() {
            texels[id] = [texels.len() as f32, cell.len() as f32, 0., 0.];
            for chunk in cell.chunks(4) {
                let mut group = [0.; 4];
                group[..chunk.len()].copy_from_slice(chunk);
                texels.push(group);
            }
        }
        texels.resize(texels.len().next_multiple_of(WIDTH), [0.; 4]);
        Some(Self { texels })
    }
}

fn source(row: &[u8], year: f64) -> Option<[Texel; 2]> {
    let mut fields = [0.; 7];
    for (field, bytes) in fields.iter_mut().zip(row.chunks_exact(4)) {
        *field = f64::from(f32::from_le_bytes(bytes.try_into().ok()?));
    }
    let [hip, ra, dec, magnitude, bv, east, north] = fields;
    if !fields.iter().all(|f| f.is_finite()) || hip < 1. || dec.abs() > 90. {
        return None;
    }
    let mut params = star::DEFAULT_P;
    for (name, value) in [
        ("raDeg", ra),
        ("decDeg", dec),
        ("julianYear", year),
        ("muAlphaStar", east),
        ("muDelta", north),
        ("magnitude", magnitude),
        ("bv", bv),
    ] {
        params[star::p_slot(name)?] = value;
    }
    let mut y = [0.; star::Y_LEN];
    star::refresh_algebraics(0., &mut y, &params).ok()?;
    let read = |name| {
        star::y_slot(name)
            .map(|i| y[i] as f32)
            .filter(|x| x.is_finite())
    };
    Some([
        [read("x")?, read("y")?, read("z")?, hip as f32],
        [read("red")?, read("green")?, read("blue")?, read("flux")?],
    ])
}

// Project a conservative interval on every face the cone can reach,
// including stars at corners, poles and across the RA origin.
fn span(component: f32, major: f32) -> RangeInclusive<usize> {
    let bound = |sign: f32| {
        let edge = component + sign * MARGIN;
        let value = edge / (major - sign * edge.signum() * MARGIN);
        (((value + 1.) * (SIDE / 2) as f32) as usize).min(SIDE - 1)
    };
    bound(-1.)..=bound(1.)
}

fn insert(cells: &mut [Vec<f32>], position: Texel, at: f32) {
    for axis in 0..3 {
        let major = position[axis].abs();
        let u = position[(axis + 1) % 3];
        let v = position[(axis + 2) % 3];
        if major + 2. * MARGIN < u.abs().max(v.abs()) {
            continue;
        }
        let face = axis * 2 + usize::from(position[axis] < 0.);
        for y in span(v, major) {
            for x in span(u, major) {
                cells[(face * SIDE + y) * SIDE + x].push(at);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const CATALOG: &[u8] = include_bytes!(concat!(
        env!("OUT_DIR"),
        "/modelica/packs/RumPakStd/Resources/Astronomy/hipparcos.bin"
    ));

    #[test]
    fn stars_preserve_photometry_and_the_pole() {
        let data = StarField::from_hipparcos(CATALOG, 1798333200.).expect("Hipparcos");
        assert!(data.texels.len().is_multiple_of(StarField::WIDTH));
        let mut found = 0;
        let mut rigel = 0.;
        let mut betelgeuse = 0.;
        for star in data.texels[CELLS..CELLS + 2 * 25723].chunks_exact(2) {
            let [x, y, z, hip] = star[0];
            let [r, g, b, v] = star[1];
            assert!((x * x + y * y + z * z - 1.).abs() < 1e-6);
            assert!(((0.2126 * r + 0.7152 * g + 0.0722 * b) / v - 1.).abs() < 1e-5);
            match hip as usize {
                11767 => {
                    assert!(z > 0.9999);
                    found += 1;
                }
                24436 => {
                    assert!(r < b);
                    rigel = v;
                    found += 1;
                }
                27989 => {
                    assert!(r > b);
                    betelgeuse = v;
                    found += 1;
                }
                32349 => {
                    assert!(v > 3.7);
                    found += 1;
                }
                _ => (),
            }
        }
        assert_eq!(found, 4);
        assert!((rigel / betelgeuse - 10f32.powf(0.4 * (0.45 - 0.18))).abs() < 1e-5);
    }

    #[test]
    fn neighbors_on_other_cube_faces_share_sources() {
        let mut cells = vec![Vec::new(); CELLS];
        insert(&mut cells, [0.57735, 0.57735, -0.57735, 1.], 42.);
        for face in [0, 2, 5] {
            assert!(
                cells[face * SIDE * SIDE..(face + 1) * SIDE * SIDE]
                    .iter()
                    .any(|c| c.contains(&42.))
            );
        }
    }
}
