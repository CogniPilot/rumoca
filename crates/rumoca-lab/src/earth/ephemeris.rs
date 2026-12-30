//! Read the position records of the bundled little-endian JPL DE440s kernel.
//! The generated Modelica evaluator owns the Chebyshev recurrence.
use super::planet;

type Vector = [f64; 3];

#[derive(Clone, Copy)]
struct Segment {
    start: f64,
    step: f64,
    offset: usize,
    stride: usize,
    count: usize,
}

fn number(bytes: &[u8], at: usize) -> Option<f64> {
    let value = f64::from_le_bytes(bytes.get(at..at + 8)?.try_into().ok()?);
    value.is_finite().then_some(value)
}

fn word(bytes: &[u8], at: usize) -> Option<usize> {
    let value = u32::from_le_bytes(bytes.get(at..at + 4)?.try_into().ok()?);
    usize::try_from(value).ok()
}

fn positive_integer(bytes: &[u8], at: usize) -> Option<usize> {
    let n = number(bytes, at)?;
    (n >= 1. && n <= bytes.len() as f64 && n.fract() == 0.).then_some(n as usize)
}

impl Segment {
    fn decode(data: &[u8], at: usize) -> Option<Self> {
        if word(data, at + 8)? != 1 || word(data, at + 12)? != 2 {
            return None;
        }
        let offset = word(data, at + 16)?.checked_sub(1)?.checked_mul(8)?;
        let end = word(data, at + 20)?.checked_mul(8)?;
        let trailer = end.checked_sub(32)?;
        let start = number(data, trailer)?;
        let step = number(data, trailer + 8)?;
        let stride = positive_integer(data, trailer + 16)?;
        let count = positive_integer(data, trailer + 24)?;
        let size = count.checked_mul(stride)?.checked_mul(8)?;
        if !(5..=44).contains(&stride)
            || !(stride - 2).is_multiple_of(3)
            || step <= 0.
            || offset.checked_add(size)? != trailer
        {
            return None;
        }
        Some(Self {
            start,
            step,
            offset,
            stride,
            count,
        })
    }

    fn coordinates(&self, data: &[u8], tdb: f64) -> Option<Vector> {
        let index = (tdb - self.start) / self.step;
        if !(0.0..=self.count as f64).contains(&index) {
            return None;
        }
        let at = self.offset + (index.floor() as usize).min(self.count - 1) * 8 * self.stride;
        let midpoint = number(data, at)?;
        let radius = number(data, at + 8)?;
        if radius <= 0. || (tdb - midpoint).abs() > radius + 0.001 {
            return None;
        }
        // The lower-order segments need zeros in their unused high degrees.
        let mut params = [0.; planet::P_LEN];
        params[planet::p_slot("midpoint")?] = midpoint;
        params[planet::p_slot("radius")?] = radius;
        params[planet::p_slot("tdb")?] = tdb;
        let base = planet::p_slot("coefficients")?;
        let length = (self.stride - 2) / 3;
        for axis in 0..3 {
            for k in 0..length {
                params[base + axis * 14 + k] = number(data, at + 16 + 8 * (axis * length + k))?;
            }
        }
        let mut y = [0.; planet::Y_LEN];
        planet::refresh_algebraics(0., &mut y, &params).ok()?;
        Some([
            y[planet::y_slot("px")?],
            y[planet::y_slot("py")?],
            y[planet::y_slot("pz")?],
        ])
    }
}

// Targets in the kernel's J2000 frame. Planets beyond Venus use system barycentres.
const TARGETS: [(usize, usize); 11] = [
    (1, 0),
    (2, 0),
    (3, 0),
    (4, 0),
    (5, 0),
    (6, 0),
    (7, 0),
    (8, 0),
    (10, 0),
    (399, 3),
    (301, 3),
];

pub struct Ephemeris {
    data: Vec<u8>,
    segments: [Segment; 11],
}

impl Ephemeris {
    pub fn from_de440s(data: Vec<u8>) -> Option<Self> {
        if data.get(..7)? != b"DAF/SPK"
            || data.get(88..96)? != b"LTL-IEEE"
            || word(&data, 8)? != 2
            || word(&data, 12)? != 6
        {
            return None;
        }
        let at = word(&data, 76)?.checked_sub(1)?.checked_mul(1024)?;
        let record = data.get(at..at.checked_add(1024)?)?;
        // All DE440s summaries fit in one DAF record.
        if number(record, 0)? != 0. {
            return None;
        }
        let count = positive_integer(record, 16)?;
        if count > 25 {
            return None;
        }
        let mut items = [None; 11];
        for k in 0..count {
            let pos = 40 + k * 40;
            let ids = (word(record, pos)?, word(record, pos + 4)?);
            if let Some(index) = TARGETS.iter().position(|target| *target == ids) {
                items[index] = Some(Segment::decode(&data, at + pos)?);
            }
        }
        let segments = items
            .into_iter()
            .collect::<Option<Vec<_>>>()?
            .try_into()
            .ok()?;
        Some(Self { data, segments })
    }

    pub(super) fn bodies(&self, tdb: f64, rotation: &[Vector; 3]) -> Option<[[f64; 4]; 9]> {
        let position =
            |index: usize, seconds: f64| self.segments[index].coordinates(&self.data, seconds);
        let earth = add(position(2, tdb)?, position(9, tdb)?);
        let sun = sub(position(8, tdb)?, earth);
        // Up is the local ellipsoid normal. The spherical approximation matters mostly for lunar parallax.
        let observer = rotation[2].map(|v| v * 6_371_000.);
        let mut bodies = [[0.; 4]; 9];
        bodies[0] = local(sub(sun, observer), rotation, 1.);
        let moon = sub(sub(position(10, tdb)?, position(9, tdb)?), observer);
        bodies[1] = local(moon, rotation, (1. - cosine(moon, sun)) / 2.);
        for (k, index) in [0, 1, 3, 4, 5, 6, 7].into_iter().enumerate() {
            let delay = length(sub(position(index, tdb)?, earth)) / 299_792_458.;
            let delta = sub(
                sub(
                    position(index, tdb - delay).or_else(|| position(index, tdb))?,
                    earth,
                ),
                observer,
            );
            bodies[k + 2] = local(
                delta,
                rotation,
                brightness(k, delta, sub(sun, observer), tdb)?,
            );
        }
        bodies
            .as_flattened()
            .iter()
            .all(|v| v.is_finite())
            .then_some(bodies)
    }
}

fn add(a: Vector, b: Vector) -> Vector {
    std::array::from_fn(|i| a[i] + b[i])
}
fn sub(a: Vector, b: Vector) -> Vector {
    std::array::from_fn(|i| a[i] - b[i])
}
fn dot(a: Vector, b: Vector) -> f64 {
    a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}
fn length(v: Vector) -> f64 {
    dot(v, v).sqrt()
}
fn cosine(a: Vector, b: Vector) -> f64 {
    (dot(a, b) / (length(a) * length(b))).clamp(-1., 1.)
}
fn local(v: Vector, r: &[Vector; 3], gain: f64) -> [f64; 4] {
    let d = length(v);
    [dot(v, r[0]) / d, dot(v, r[1]) / d, dot(v, r[2]) / d, gain]
}

fn brightness(k: usize, delta: Vector, sun: Vector, tdb: f64) -> Option<f64> {
    use super::flux;
    let mut params = flux::DEFAULT_P;
    params[flux::p_slot("planet")?] = k as f64;
    params[flux::p_slot("centuries")?] = tdb / (36525. * 86400.);
    let heliocentric = sub(delta, sun);
    for (key, value) in ["x", "y", "z", "u", "v", "w"]
        .into_iter()
        .zip(delta.into_iter().chain(heliocentric))
    {
        params[flux::p_slot(key)?] = value / 149_597_870_700.;
    }
    let mut y = [0.; flux::Y_LEN];
    flux::refresh_algebraics(0., &mut y, &params).ok()?;
    Some(y[flux::y_slot("flux")?])
}
