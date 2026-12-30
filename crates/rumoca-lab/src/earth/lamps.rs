//! Position unresolved ground lights in screen tiles for the Earth pass.
//! The optics and flash sequence come from the compiled Modelica lamp model.
use super::lamp;

const TILE: usize = 16;
pub const LAMP_GRID_WIDTH: usize = 512;
const ROW: usize = LAMP_GRID_WIDTH * 4;
const RECORD: usize = 20;

#[derive(Clone, Copy)]
struct Lamp {
    position: [f32; 3],
    tint: [f32; 3],
    direction: [f32; 2],
    power: f32,
}

fn linear(c: u8) -> f32 {
    let x = c as f32 / 255.;
    if x < 0.04045 {
        x / 12.92
    } else {
        ((x + 0.055) / 1.055).powf(2.4)
    }
}

impl Lamp {
    fn from_bytes(b: &[u8]) -> Self {
        let read = |k| f32::from_le_bytes([b[k], b[k + 1], b[k + 2], b[k + 3]]);
        Self {
            position: [read(0), read(4), read(8)],
            tint: [b[12], b[13], b[14]].map(linear),
            direction: [b[16], b[17]].map(|x| (x as i8) as f32 / 127.),
            power: f32::from(u16::from_le_bytes([b[18], b[19]])) / 1000.,
        }
    }
}

// Bind the compiled inputs once per camera. Gain and pulse are the model's
// gates common to an entire circuit, independent of direction and distance.
struct Profile {
    params: [f64; lamp::P_LEN],
    circuit: usize,
    distance: usize,
    side: usize,
    power: usize,
    gain: usize,
    pulse: usize,
    radiance: usize,
    diameter: usize,
}

impl Profile {
    fn new(camera: &[f32; 25]) -> Self {
        let input = |name| lamp::p_slot(name).expect("LampProfile input");
        let output = |name| lamp::y_slot(name).expect("LampProfile output");
        let mut params = lamp::DEFAULT_P;
        params[input("seconds")] = camera[19].into();
        params[input("sunHeight")] = camera[20].into();
        params[input("visibility")] = camera[21].into();
        Self {
            params,
            circuit: input("circuit"),
            distance: input("distance"),
            side: input("side"),
            power: input("power"),
            gain: output("gain"),
            pulse: output("pulse"),
            radiance: output("radiance"),
            diameter: output("diameter"),
        }
    }

    fn sample(&mut self, distance: f32, side: f32, power: f32) -> Option<[f64; lamp::Y_LEN]> {
        self.params[self.distance] = distance.into();
        self.params[self.side] = side.into();
        self.params[self.power] = power.into();
        let mut y = [0.; lamp::Y_LEN];
        lamp::refresh_algebraics(0., &mut y, &self.params).ok()?;
        Some(y)
    }

    fn active(&mut self, group: &Circuit) -> bool {
        self.params[self.circuit] = group.id.into();
        group.range.len() == 1
            || self
                .sample(1., 1., 1.)
                .is_none_or(|y| y[self.gain] != 0. && y[self.pulse] != 0.)
    }

    fn project(&mut self, light: &Lamp, camera: &[f32; 25]) -> Option<[f32; 3]> {
        let [x, y, z] = std::array::from_fn(|i| camera[i + 16] - light.position[i]);
        let distance = (x * x + y * y + z * z).sqrt().max(0.01);
        let [dx, dz] = light.direction;
        let side = if dx == 0. && dz == 0. {
            1.
        } else {
            (x * dx + z * dz) / distance
        };
        let y = self.sample(distance, side, light.power)?;
        let intensity = y[self.radiance] as f32;
        let radius = y[self.diameter] as f32 * 0.5 * camera[24];
        (intensity > 0.0003).then_some([distance, intensity, radius.clamp(0.5, 63.75)])
    }
}

struct Circuit {
    id: i8,
    range: std::ops::Range<usize>,
}

/// Rows of the tile directory followed by linked [xy, range, tint, size|next] texels.
#[derive(Default)]
pub struct LampGrid {
    lights: Vec<Lamp>,
    circuits: Vec<Circuit>,
    texels: Vec<u32>,
}

impl LampGrid {
    /// Y-up east, up, south coordinates in metres, sRGB, circuit, heading and millicandela scale.
    pub fn install(&mut self, data: &[u8]) -> bool {
        self.lights.clear();
        self.circuits.clear();
        if !data.len().is_multiple_of(RECORD) {
            return false;
        }
        // Keep contiguous runs in survey order: tile list links depend on it.
        self.lights.reserve(data.len() / RECORD);
        for (i, record) in data.chunks_exact(RECORD).enumerate() {
            self.lights.push(Lamp::from_bytes(record));
            let id = record[15] as i8;
            match self.circuits.last_mut() {
                Some(run) if run.id == id => run.range.end = i + 1,
                _ => self.circuits.push(Circuit {
                    id,
                    range: i..i + 1,
                }),
            }
        }
        true
    }

    /// Column-major clip-from-world, eye, time, sun elevation sine, visibility, viewport, DPI.
    pub fn project(&mut self, camera: &[f32; 25]) -> &[u32] {
        self.texels.clear();
        let w = camera[22];
        let h = camera[23];
        if !(1. ..=16000.).contains(&w) || !(1. ..=16000.).contains(&h) || self.lights.is_empty() {
            return &[];
        }
        let stride = (w as usize).div_ceil(TILE);
        self.texels
            .resize(stride * (h as usize).div_ceil(TILE) * 4, 0);
        let mut profile = Profile::new(camera);
        for group in &self.circuits {
            if !profile.active(group) {
                continue;
            }
            for light in &self.lights[group.range.clone()] {
                let [x, y, z] = light.position;
                let clip = |i: usize| {
                    camera[i] * x + camera[4 + i] * y + camera[8 + i] * z + camera[12 + i]
                };
                let depth = clip(3);
                if depth < 0.05 {
                    continue;
                }
                let u = (1. + clip(0) / depth) * 0.5 * w;
                let v = (1. - clip(1) / depth) * 0.5 * h;
                if !(0. ..w).contains(&u) || !(0. ..h).contains(&v) {
                    continue;
                }
                let Some([d, brightness, r]) = profile.project(light, camera) else {
                    continue;
                };
                let tint = light
                    .tint
                    .map(|t| (t * brightness * 512.).sqrt().mul_add(16., 0.5).min(1023.) as u32);
                let rgb = tint[0] | (tint[1] << 10) | (tint[2] << 20);
                insert(&mut self.texels, stride, [w, h], [u, v, d, r], rgb);
            }
        }
        self.texels
            .resize(self.texels.len().next_multiple_of(ROW), 0);
        &self.texels
    }
}

fn insert(data: &mut Vec<u32>, stride: usize, [w, h]: [f32; 2], [u, v, d, r]: [f32; 4], rgb: u32) {
    let xy = ((u * 4.).round() as u32) | (((v * 4.).round() as u32) << 16);
    let size = ((r * 4.).round() as u32) << 24;
    let tiles = |c: f32, end: f32| {
        (c - r) as usize / TILE..=((c + r) as usize).min(end as usize - 1) / TILE
    };
    for y in tiles(v, h) {
        for x in tiles(u, w) {
            if data.len() >= ROW * 4096 {
                return;
            }
            let head = (y * stride + x) * 4;
            let next = data[head];
            data[head] = (data.len() / 4) as u32;
            data.extend([xy, d.to_bits(), rgb, size | next]);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn circuit_runs_match_individual_lamps_as_daylight_and_flashes_change() {
        let ids = [-1i8, -1, 0, 1, 1, 2, 2, -1, -1, 0];
        let mut records = [[0u8; RECORD]; 10];
        for (i, (record, id)) in records.iter_mut().zip(ids).enumerate() {
            record[8..12].copy_from_slice(&(i as f32).to_le_bytes());
            record[12..15].fill(255);
            record[15] = id as u8;
            record[18..].copy_from_slice(&1000u16.to_le_bytes());
        }
        let mut grouped = LampGrid::default();
        let mut single = LampGrid::default();
        assert!(grouped.install(records.as_flattened()));
        assert!(single.install(records.as_flattened()));
        assert_eq!(grouped.circuits.len(), 6);
        single.circuits = ids
            .into_iter()
            .enumerate()
            .map(|(i, id)| Circuit {
                id,
                range: i..i + 1,
            })
            .collect();

        let mut view = [0.; 25];
        view[15] = 1.;
        view[18] = 40.;
        view[21..].copy_from_slice(&[10000., 64., 64., 1.]);
        for (time, sun) in [(0., 1.), (0.25, 1.), (0.025, 0.), (0.25, -1.), (0., 1.)] {
            view[19] = time;
            view[20] = sun;
            assert_eq!(grouped.project(&view), single.project(&view));
        }
        assert!(!grouped.install(&[1]));
        assert!(grouped.project(&view).is_empty());
    }

    #[test]
    fn darkness_reveals_street_lights_while_the_runway_stays_lit() {
        let mut grid = LampGrid::default();
        let mut record = [0; RECORD];
        record[12..15].fill(255);
        record[15] = 255;
        record[18..].copy_from_slice(&1000u16.to_le_bytes());
        assert!(grid.install(&record));
        let mut view = [0.; 25];
        view[15] = 1.;
        view[18] = 40.;
        view[20] = 1.;
        view[21..].copy_from_slice(&[10000., 64., 64., 1.]);
        let tile = 4 * (4 * 2 + 2);
        assert_eq!(grid.project(&view)[tile], 0);
        view[20] = -0.5;
        let data = grid.project(&view);
        let entry = data[tile] as usize * 4;
        assert!(entry >= 16 * 4);
        assert_eq!(f32::from_bits(data[entry + 1]), 40.);
        assert_eq!(data.len() % ROW, 0);
        record[15] = 0;
        assert!(grid.install(&record));
        view[20] = 1.;
        assert_ne!(grid.project(&view)[tile], 0);
        view[15] = -1.;
        assert_eq!(grid.project(&view)[tile], 0);
        assert!(!grid.install(&record[1..]));
    }
}
