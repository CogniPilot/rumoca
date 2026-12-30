//! Modelica selects the four survey samples around the listener and sets
//! each loop's gain from local height, urban cover solar elevation and local wind.
use super::{ClipPath, Track};
use std::path::Path;

audio_kernel!(landscape_cell);
audio_kernel!(landscape_mix);

#[derive(serde::Deserialize)]
pub struct Ambience {
    outdoor: String,
    city: String,
    wind: String,
    crickets: String,
    gale: Option<String>,
    width: f64,
    side: usize,
    ground: Vec<f64>,
    urban: Vec<f64>,
}

impl Ambience {
    pub fn bind(&self, packs: &Path, local: &Path) -> Option<Vec<Track>> {
        let cells = self.side.checked_mul(self.side)?;
        if self.side < 2
            || !self.width.is_finite()
            || self.width <= 0.
            || self.ground.len() != cells
            || self.urban.len() != cells
        {
            return None;
        }
        let track = |uri: &str| {
            Some(Track::new(
                ClipPath::parse(uri)?.resolve(packs, local),
                true,
            ))
        };
        let mut tracks = vec![
            track(&self.outdoor)?,
            track(&self.city)?,
            track(&self.wind)?,
            track(&self.crickets)?,
        ];
        if let Some(gale) = &self.gale {
            tracks.push(track(gale)?);
        }
        Some(tracks)
    }

    fn gains(&self, [x, altitude, z]: [f32; 3], sun_up: f32, wind: [f64; 2]) -> Option<[f64; 5]> {
        let [east, north] = if self.gale.is_some() { wind } else { [0.; 2] };
        let [a, b, c, d, u, v] = landscape_cell::sample(
            [
                ("x", x.into()),
                ("z", z.into()),
                ("width", self.width),
                ("side", self.side as f64),
            ],
            ["first", "second", "third", "fourth", "u", "v"],
        )?;
        let [a, b, c, d] = [a, b, c, d].map(|index| index as usize);
        landscape_mix::sample(
            [
                ("altitude", altitude.into()),
                ("u", u),
                ("v", v),
                ("ground1", *self.ground.get(a)?),
                ("ground2", *self.ground.get(b)?),
                ("ground3", *self.ground.get(c)?),
                ("ground4", *self.ground.get(d)?),
                ("urban1", *self.urban.get(a)?),
                ("urban2", *self.urban.get(b)?),
                ("urban3", *self.urban.get(c)?),
                ("urban4", *self.urban.get(d)?),
                ("sunUp", sun_up.into()),
                ("windEast", east),
                ("windNorth", north),
            ],
            ["outdoor", "city", "wind", "crickets", "gale"],
        )
    }

    pub fn present(
        &self,
        tracks: &[Track],
        eye: Option<[f32; 3]>,
        sun_up: f32,
        wind: [f64; 2],
        level: f32,
    ) {
        let gains = eye
            .and_then(|position| self.gains(position, sun_up, wind))
            .unwrap_or_default();
        for (track, gain) in tracks.iter().zip(gains) {
            track.present(level * gain as f32, 0., false);
        }
    }
}
