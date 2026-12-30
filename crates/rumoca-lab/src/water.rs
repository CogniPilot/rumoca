//! Presentation binding for Rumoca.Marine.Environment.SpectralSurface.
//! Sample the slow elevation field once per new grid, independently of frame rate.

mod trace;
pub use trace::{Release, TRACK_POINTS};

pub use crate::earth::{SPECTRUM_CELLS as CELLS, SPECTRUM_SIDE as SIDE};
pub const SPACING: f32 = 2.;
const SECTIONS: usize = 14;
const WAKE_FLOATS: usize = 3 + 6 * SECTIONS;

/// Signal names issued by a Modelica displacement wake declaration.
#[derive(Clone, Copy, Debug)]
pub struct Source {
    pub field: &'static str,
    pub heading: &'static str,
    pub forward: &'static str,
    pub lateral: &'static str,
    pub single_bow: bool,
}

impl Source {
    fn append(self, fields: &mut Vec<String>) {
        fields.extend([self.heading, self.forward, self.lateral].map(str::to_owned));
        for i in 1..=SECTIONS {
            for j in 1..=6 {
                fields.push(format!("{}[{i},{j}]", self.field));
            }
        }
    }
}

#[derive(Clone, Debug)]
pub struct Surface {
    pub tide: f32,
    pub swell: [f32; 4],
    pub tile: Vec<f32>,
    pub wake: Vec<f32>,
    pub release: Option<Release>,
}

impl Surface {
    /// Decode a committed player frame for renderers in a separate WASM instance.
    pub fn from_packed(data: &[f32]) -> Result<Self, &'static str> {
        let Some((&[tide, spacing, a, b, c, d], grid)) = data.split_first_chunk::<6>() else {
            return Err("Missing spectral surface header");
        };
        let Some((tile, tail)) = grid.split_first_chunk::<CELLS>() else {
            return Err("Incomplete spectral surface grid");
        };
        let (wake, release) = match tail.len() {
            0 | WAKE_FLOATS => (tail, None),
            n if n == WAKE_FLOATS + Release::FLOATS => {
                let (wake, payload) = tail.split_at(WAKE_FLOATS);
                (wake, Some(Release::decode(payload)))
            }
            _ => return Err("Invalid displacement wake length"),
        };
        if spacing != SPACING || !data.iter().all(|x| x.is_finite()) {
            return Err("Invalid spectral surface spacing or sample");
        }
        Ok(Self {
            tide,
            swell: [a, b, c, d],
            tile: tile.to_vec(),
            wake: wake.to_vec(),
            release,
        })
    }

    pub fn packed(self) -> Vec<f32> {
        let extra = self.release.as_ref().map_or(0, |_| Release::FLOATS);
        let mut data = Vec::with_capacity(6 + CELLS + self.wake.len() + extra);
        data.extend([self.tide, SPACING]);
        data.extend(self.swell);
        data.extend(self.tile);
        data.extend(self.wake);
        if let Some(release) = self.release {
            release.append(&mut data);
        }
        data
    }
}

struct Grid {
    time: f64,
    prior: Vec<f32>,
    latest: Vec<f32>,
}

impl Grid {
    fn sample(&self, time: f64) -> Vec<f32> {
        let part = ((time - self.time) / 0.2).clamp(0., 1.) as f32;
        self.prior
            .iter()
            .zip(&self.latest)
            .map(|(a, b)| a + part * (b - a))
            .collect()
    }
}

#[derive(Default)]
pub struct Sampler {
    source: Option<Source>,
    absent: bool,
    fields: Vec<String>,
    cells: Vec<String>,
    grid: Option<Grid>,
    history: trace::History,
}

fn finite(
    values: impl ExactSizeIterator<Item = Option<f64>>,
    count: usize,
) -> Result<Vec<f32>, String> {
    if values.len() != count {
        return Err(format!(
            "Expected {count} water samples, received {}",
            values.len()
        ));
    }
    values
        .map(|item| {
            item.map(|v| v as f32)
                .filter(|v| v.is_finite())
                .ok_or_else(|| "Incomplete or nonfinite spectral surface".into())
        })
        .collect()
}

impl Sampler {
    pub fn new(source: Option<Source>) -> Self {
        Self {
            source,
            ..Self::default()
        }
    }

    pub fn reset(&mut self) {
        self.grid = None;
        self.history = trace::History::default();
    }

    /// Read only committed state. A world without the grid marker has no dynamic mesh.
    pub fn read(
        &mut self,
        time: f64,
        origin: [f64; 3],
        mut fetch: impl FnMut(&[String]) -> Result<Vec<Option<f64>>, String>,
    ) -> Result<Option<Surface>, String> {
        if self.absent {
            return Ok(None);
        }
        if self.fields.is_empty() {
            self.fields = vec![
                "world.boatWater.gridStamp".into(),
                "world.boatWater.tide".into(),
            ];
            self.fields
                .extend((1..=4).map(|n| format!("world.swell[{n}]")));
            if let Some(source) = self.source {
                source.append(&mut self.fields);
            }
        }
        let fields = fetch(&self.fields)?;
        if fields.first() == Some(&None) && self.grid.is_none() {
            self.absent = true;
            return Ok(None);
        }
        let stamp = fields.first().copied().flatten().unwrap_or(f64::NAN);
        let head = finite(fields.into_iter(), self.fields.len())?;
        let single_bow = self.source.is_some_and(|source| source.single_bow);
        self.history_frame(time, origin, stamp, head, single_bow, |cells| {
            if cells.is_empty() {
                *cells = (1..=SIDE)
                    .flat_map(|i| (1..=SIDE).map(move |j| format!("world.boatWater.tile[{i},{j}]")))
                    .collect();
            }
            finite(fetch(cells)?.into_iter(), CELLS)
        })
        .map(Some)
    }

    /// Workers that already bind the field names publish the same observation
    /// as contiguous scalars (stamp, tide, swell and optional displacement)
    /// and supply the wake layout from the fleet declaration.
    pub fn read_fields(
        &mut self,
        time: f64,
        origin: [f64; 3],
        fields: &[f64],
        tile: &[f64],
        single_bow: bool,
    ) -> Result<Surface, String> {
        if fields.len() != 6 && fields.len() != 6 + WAKE_FLOATS {
            return Err("Incomplete surface observation".into());
        }
        let head = finite(fields.iter().copied().map(Some), fields.len())?;
        self.history_frame(time, origin, fields[0], head, single_bow, |_| {
            finite(tile.iter().copied().map(Some), CELLS)
        })
    }

    fn history_frame(
        &mut self,
        time: f64,
        origin: [f64; 3],
        stamp: f64,
        mut head: Vec<f32>,
        single_bow: bool,
        fetch_tile: impl FnOnce(&mut Vec<String>) -> Result<Vec<f32>, String>,
    ) -> Result<Surface, String> {
        if self.grid.as_ref().is_none_or(|grid| grid.time != stamp) {
            let latest = fetch_tile(&mut self.cells)?;
            let prior = self
                .grid
                .take()
                .filter(|g| stamp > g.time && stamp - g.time < 0.21)
                .map(|grid| grid.latest)
                .unwrap_or_else(|| latest.clone());
            self.grid = Some(Grid {
                time: stamp,
                prior,
                latest,
            });
        }
        let wake = head.split_off(6);
        let release = self.history.sample(time, origin, &wake, single_bow)?;
        Ok(Surface {
            tide: head[1],
            swell: [head[2], head[3], head[4], head[5]],
            tile: self.grid.as_ref().expect("sampled grid").sample(time),
            wake,
            release,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn packed_surface_round_trips_every_wave_and_release_channel() {
        for extra in [0, WAKE_FLOATS, WAKE_FLOATS + Release::FLOATS] {
            let mut data: Vec<_> = (0..6 + CELLS + extra).map(|i| i as f32 - 250.).collect();
            data[1] = SPACING;
            assert_eq!(Surface::from_packed(&data).unwrap().packed(), data);
            assert!(Surface::from_packed(&data[..data.len() - 1]).is_err());
            data[1] = SPACING * 2.;
            assert!(Surface::from_packed(&data).is_err());
            data[1] = SPACING;
            *data.last_mut().unwrap() = f32::NAN;
            assert!(Surface::from_packed(&data).is_err());
        }
    }

    #[test]
    fn refreshes_only_on_new_samples_and_drops_history_on_reset() {
        let mut source = Sampler::default();
        let mut reads = 0;
        let mut sample = |source: &mut Sampler, t: f64, stamp: f64| {
            source
                .read(t, [0.; 3], |names| {
                    if names.len() == 6 {
                        return Ok(vec![
                            Some(stamp),
                            Some(0.3),
                            Some(1.),
                            Some(-t),
                            Some(0.),
                            Some(0.2),
                        ]);
                    }
                    reads += 1;
                    assert_eq!(names[SIDE], "world.boatWater.tile[2,1]");
                    Ok(vec![Some(stamp); CELLS])
                })
                .unwrap()
                .unwrap()
        };
        assert_eq!(sample(&mut source, 0., 0.).tile[0], 0.);
        assert_eq!(sample(&mut source, 0.2, 0.2).tile[0], 0.);
        let halfway = sample(&mut source, 0.3, 0.2);
        assert!((halfway.tile[0] - 0.1).abs() < 1e-5);
        assert_eq!(halfway.swell[1], -0.3);
        source.reset();
        assert_eq!(sample(&mut source, 0., 0.).tile[0], 0.);
        assert_eq!(reads, 3);
    }

    #[test]
    fn inspection_uses_the_hulls_actual_station_count_and_bow_layout() {
        for (entity, samples, single_bow) in [
            ("Hobie16", 24, false),
            ("SeaRaySundancer320", 12, true),
            ("BostonWhaler190", 4, true),
        ] {
            let panel = crate::Panel::for_entity(entity).unwrap();
            assert_eq!(panel.wake.unwrap().single_bow, single_bow, "{entity}");
            let layer = |name| panel.paths.iter().find(|set| set.layer == name).unwrap();
            let hull = layer("pontoons");
            assert_eq!(hull.strips * hull.knots, samples, "{entity}");
            assert_eq!(layer("showLoads").display_unit, "N");
            for name in ["airFlow", "currentFlow"] {
                assert_eq!(layer(name).layout, "vectors");
                assert_eq!(layer(name).display_unit, "m/s");
            }
        }
    }

    #[test]
    fn worker_fields_preserve_grid_interpolation_and_release_history() {
        for (entity, single_bow) in [
            ("Hobie16", false),
            ("PilothouseSloop", true),
            ("BostonWhaler190", true),
            ("SeaRaySundancer320", true),
        ] {
            compare_worker_releases(entity, single_bow);
        }
    }

    fn compare_worker_releases(entity: &str, single_bow: bool) {
        let panel = crate::Panel::for_entity(entity).unwrap();
        let mut named = Sampler::new(panel.outputs(true, 0).wake);
        let mut worker = Sampler::default();
        let mut fields = [0.; 6 + WAKE_FLOATS];
        fields[1..9].copy_from_slice(&[0.1, 0.2, 0.3, 0.4, 0.5, 1., 6., 0.2]);
        for (stations, offset) in fields[9..].chunks_exact_mut(42).zip([0.65, -0.65]) {
            stations[36..].copy_from_slice(&[4., offset, 0.12, 0.04, 4.5, 0.49]);
        }
        for (time, stamp) in [(0., 0.), (0.2, 0.2), (0.3, 0.2), (0.4, 0.4)] {
            let origin = [time * 4., -2., 0.];
            fields[0] = stamp;
            fields[11] = time;
            let tile = [stamp; CELLS];
            let simulation = named
                .read(time, origin, |names| {
                    let values: &[f64] = if names.len() == CELLS { &tile } else { &fields };
                    Ok(values.iter().copied().map(Some).collect())
                })
                .unwrap()
                .unwrap();
            let fresh: &[f64] = if time == stamp { &tile } else { &[] };
            let viewport = worker
                .read_fields(time, origin, &fields, fresh, single_bow)
                .unwrap();
            let wake = viewport.release.as_ref().unwrap();
            assert_eq!(wake.bow[0][1], if single_bow { 0. } else { 0.65 });
            assert_eq!(
                wake.jets.iter().filter(|jet| jet[5] > 0.).count(),
                if single_bow { 2 } else { 4 }
            );
            assert_eq!(viewport.packed(), simulation.packed(), "{entity} at {time}");
        }
    }

    #[test]
    fn displacement_changes_between_grid_samples() {
        let mut source = Sampler::new(Some(Source {
            field: "sections",
            heading: "yaw",
            forward: "u",
            lateral: "v",
            single_bow: false,
        }));
        let mut cells = 0;
        for t in [0., 0.1] {
            let result = source
                .read(t, [0.; 3], |names| {
                    if names.len() == CELLS {
                        cells += 1;
                        return Ok(vec![Some(0.); CELLS]);
                    }
                    assert_eq!(&names[6..9], ["yaw", "u", "v"]);
                    assert_eq!(names[9], "sections[1,1]");
                    assert_eq!(names[15], "sections[2,1]");
                    assert_eq!(names.last().unwrap(), "sections[14,6]");
                    let mut fields = vec![Some(0.); names.len()];
                    fields[11] = Some(t);
                    Ok(fields)
                })
                .unwrap()
                .unwrap();
            assert_eq!(result.wake.len(), crate::earth::WAKE_INPUTS);
            assert_eq!(result.packed()[crate::earth::WAVE_INPUTS + 5], t as f32);
        }
        assert_eq!(cells, 1);
    }

    #[test]
    fn missing_grid_is_optional_broken_grid_is_an_error() {
        let mut dry = Sampler::default();
        assert!(
            dry.read(0., [0.; 3], |_| Ok(vec![None; 6]))
                .unwrap()
                .is_none()
        );
        assert!(
            dry.read(1., [0.; 3], |_| panic!("unnecessary read"))
                .unwrap()
                .is_none()
        );
        let mut wet = Sampler::default();
        assert!(wet.read(0., [0.; 3], |_| Ok(vec![Some(0.); 6])).is_err());
    }
}
