//! Portable local observations from the Lab v1 weather file.
use crate::earth::Weather;
use serde::Deserialize;
use std::collections::BTreeMap;

crate::projection::scene_projection!(fields, "forecast_fields");
crate::projection::scene_projection!(frame, "forecast_frame");
crate::projection::scene_projection!(edit, "forecast_edit");

type Values = BTreeMap<String, f64>;

#[derive(Deserialize)]
struct Report {
    utc: f64,
    values: Values,
    clouds: Option<CloudGrid>,
}

#[derive(Deserialize)]
struct CloudGrid {
    width: usize,
    height: usize,
    cells: String,
}

impl CloudGrid {
    // The optional global layer has one byte per cell, exactly 86,880 base64 digits.
    fn valid(&self) -> bool {
        self.width == 360
            && self.height == 181
            && self.cells.len() == self.width * self.height / 3 * 4
            && self
                .cells
                .bytes()
                .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'+' | b'/'))
    }
}

#[derive(Deserialize)]
struct Override {
    time: f64,
    #[serde(default)]
    clear: bool,
    values: Values,
}

#[derive(Deserialize)]
struct File {
    version: u32,
    epoch: Option<f64>,
    frames: Vec<Report>,
    #[serde(default)]
    overrides: Vec<Override>,
}

/// Ordered observations and timed edits, sampled independently of rendering order.
#[derive(Deserialize)]
#[serde(try_from = "File")]
pub struct Forecast {
    epoch: f64,
    frames: Vec<Report>,
    edits: Vec<Override>,
}

fn check(values: &Values, partial: bool) -> Result<(), String> {
    let mut p = fields::DEFAULT_P;
    for (name, &value) in values {
        if !value.is_finite() {
            return Err(format!("Invalid weather field {name}"));
        }
        if let Some(slot) = fields::p_slot(name) {
            p[slot] = value;
        } else if partial && !matches!(name.as_str(), "east" | "north") {
            return Err(format!("Unknown weather field {name}"));
        }
    }
    let labels = [
        "kelvin",
        "rain",
        "snow",
        "hail",
        "low",
        "middle",
        "high",
        "visibility",
    ];
    let valid = fields::sample(
        &p,
        [
            "kelvinValid",
            "rainValid",
            "snowValid",
            "hailValid",
            "lowValid",
            "middleValid",
            "highValid",
            "visibilityValid",
        ],
    )?;
    for (name, ok) in labels.into_iter().zip(valid) {
        if values.contains_key(name) && ok == 0. {
            return Err(format!("Invalid weather field {name}"));
        }
    }
    if !partial {
        for name in [
            "east", "north", "kelvin", "rain", "snow", "low", "middle", "high",
        ] {
            if !values.contains_key(name) {
                return Err(format!("Missing weather field {name}"));
            }
        }
    }
    Ok(())
}

impl TryFrom<File> for Forecast {
    type Error = String;

    fn try_from(mut file: File) -> Result<Self, String> {
        if file.version != 1 || file.frames.is_empty() {
            return Err("Expected a v1 weather file with at least one observation".into());
        }
        let epoch = file.epoch.unwrap_or(file.frames[0].utc);
        let mut previous = f64::NEG_INFINITY;
        for report in &file.frames {
            if !(epoch.is_finite() && report.utc.is_finite() && report.utc > previous) {
                return Err("Weather UTC values must increase".into());
            }
            previous = report.utc;
            if report.clouds.as_ref().is_some_and(|clouds| !clouds.valid()) {
                return Err("Invalid global cloud grid".into());
            }
            check(&report.values, false)?;
        }
        for event in &file.overrides {
            if !event.time.is_finite() || event.time < 0. {
                return Err("Invalid weather override time".into());
            }
            check(&event.values, true)?;
        }
        file.overrides
            .sort_by(|a, b| a.time.partial_cmp(&b.time).expect("finite times"));
        Ok(Self {
            epoch,
            frames: file.frames,
            edits: file.overrides,
        })
    }
}

fn apply(weather: &mut Weather, values: &Values) {
    for (name, &value) in values {
        match name.as_str() {
            "east" => weather.east = value,
            "north" => weather.north = value,
            "kelvin" => weather.kelvin = value,
            "rain" => weather.rain = value,
            "snow" => weather.snow = value,
            "hail" => weather.hail = value,
            "visibility" => weather.visibility = value,
            "low" => weather.layers[0] = value,
            "middle" => weather.layers[1] = value,
            "high" => weather.layers[2] = value,
            _ => {}
        }
    }
}

impl Forecast {
    /// Quick settings apply to the selected report. A clear restores that combination.
    pub fn at(
        &self,
        seconds: f64,
        origin: [f64; 2],
        settings: impl FnOnce(&mut Weather),
    ) -> Option<Weather> {
        let [_, elapsed] = Weather::forecast_clock(self.epoch, seconds)?;
        let mut weather = Weather::at_site(self.epoch, elapsed, origin, [0.; 2], 0., 0.)?;
        let mut chosen = &self.frames[0];
        let mut due = f64::MAX;
        for (i, report) in self.frames.iter().enumerate() {
            let mut p = frame::DEFAULT_P;
            for (name, value) in [
                ("epoch", self.epoch),
                ("utc", weather.utc),
                ("validUtc", report.utc),
                ("first", f64::from(i == 0)),
            ] {
                p[frame::p_slot(name)?] = value;
            }
            let [current, next] = frame::sample(&p, ["current", "nextTime"]).ok()?;
            if current == 0. {
                due = next;
                break;
            }
            chosen = report;
        }
        apply(&mut weather, &chosen.values);
        settings(&mut weather);
        let base = weather;
        for event in &self.edits {
            let mut p = edit::DEFAULT_P;
            for (name, value) in [
                ("elapsed", elapsed),
                ("scheduled", event.time),
                ("clear", f64::from(event.clear)),
                ("observationDue", due),
            ] {
                p[edit::p_slot(name)?] = value;
            }
            let [active, restore] = edit::sample(&p, ["active", "restore"]).ok()?;
            if active == 0. {
                break;
            }
            if restore > 0. {
                weather = base;
            }
            apply(&mut weather, &event.values);
        }
        Some(weather)
    }
}
