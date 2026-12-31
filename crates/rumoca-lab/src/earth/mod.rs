//! One Earth weather sample and ICRF observer for native and WebAssembly views.
//!
//! `packages/lab/weather-evaluator.rs` compiles this module on its own with `rustc`, without the
//! crate's dependencies and with no other module of the crate than `projection`. What reads files
//! or the session's actions therefore lives outside it.
/// Dimensions of the incident spectral grid published by a world.
pub const SPECTRUM_SIDE: usize = 32;
pub const SPECTRUM_CELLS: usize = SPECTRUM_SIDE * SPECTRUM_SIDE;

pub mod beams;
mod ephemeris;
mod inspection;
pub use inspection::{
    WAKE_INPUTS, WAKE_POINTS, WAKE_SIDE, WAVE_INPUTS, WAVE_POINTS, WAVE_SIDE, WaveLayer,
    inspect_wake, inspect_water, wake_contours, wake_sources, water_eye_height,
};
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod bound_wake {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/bound_wake.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
pub(crate) mod hull_release {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/hull_release.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod wake_source {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/wake_source.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod contour_model {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/wake_contours.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod water_grid {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/water_grid.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod water_cell {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/water_cell.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod water_patch {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/water_patch.rs"));
}
mod lamps;
pub use lamps::{LAMP_GRID_WIDTH, LampGrid};
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod lamp {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/lamp.rs"));
}
mod stars;
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod light {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/light.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod flux {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/flux.rs"));
}
mod lighting;
pub use lighting::{CloudTravel, Lighting, SkyStyle, cloud_volume};
pub use stars::StarField;
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod star {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/star.rs"));
}
pub use ephemeris::Ephemeris;

#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod frame {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/frame.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod planet {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/planet.rs"));
}
#[rustfmt::skip]
#[allow(dead_code, non_snake_case)]
mod sample {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/sample.rs"));
}

#[allow(dead_code, non_snake_case)]
mod forecast_clock {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/earth/generated/forecast_clock.rs"
    ));
}

#[allow(dead_code, non_snake_case)]
mod forecast_source {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/earth/generated/forecast_source.rs"
    ));
}

crate::projection::scene_projection!(reflection, "reflection_capture");
crate::projection::scene_projection!(reflection_inputs, "reflection_key");
crate::projection::scene_projection!(tree, "tree_bend");
crate::projection::scene_projection!(stand, "tree_range");
crate::projection::scene_projection!(deposit, "surface_store");
crate::projection::scene_projection!(season, "season");
crate::projection::scene_projection!(fixture, "room_source");

crate::projection::scene_projection!(pane, "room_lighting");

/// Project a closed pane's glTF corner into its light gain and room key.
pub fn room_lighting(anchor: [f32; 3]) -> [f32; 2] {
    pane::sample(&anchor.map(f64::from), ["gain", "phase"])
        .expect("CityFinish.RoomLighting")
        .map(|v| v as f32)
}

/// Project an ENU glTF room fixture into shader position, radius, radiance and rank.
pub fn room_source(eye: [f32; 3], source: [f32; 8], sun_up: f32, shelter:f32) -> [f32; 8] {
    let [x, y, z] = eye;
    let [e, n, u, radius, intensity, r, g, b] = source;
    fixture::sample(
        &[x, y, z, e, n, u, radius, intensity, r, g, b, sun_up, shelter].map(f64::from),
        ["x", "y", "z", "radius", "red", "green", "blue", "priority"],
    )
    .expect("SurfaceDetail.RoomSource")
    .map(|v| v as f32)
}

/// The local forecast clock selects the season unless `choice`, a position in the season menu,
/// requests an explicit appearance.
pub fn landscape_season(
    weather: &Weather,
    altitude_datum: f64,
    winter_snowline: f64,
    choice: usize,
) -> [f32; 4] {
    let mut input = season::DEFAULT_P;
    for (name, value) in [
        ("utc", weather.utc),
        ("latitude", weather.latitude),
        ("kelvin", weather.kelvin),
        ("altitudeDatum", altitude_datum),
        ("choice", choice as f64),
        ("winterSnowline", winter_snowline),
    ] {
        input[season::p_slot(name).expect("Season input")] = value;
    }
    season::sample(&input, ["spring", "autumn", "winter", "snowline"])
        .expect("Timeline.Season")
        .map(|v| v as f32)
}

/// One weather history per scene. Camera motion and tile loading do not restart it.
#[derive(Default)]
pub struct SurfaceStore {
    previous: Option<f64>,
    retained: [f64; 3],
}

impl SurfaceStore {
    pub fn advance(&mut self, seconds: f64, rain: f64, snow: f64) -> [f32; 4] {
        let [water, pack, dry] = self.retained;
        let mut input = deposit::DEFAULT_P;
        for (name, value) in [
            ("seconds", seconds),
            ("previous", self.previous.replace(seconds).unwrap_or(-1.)),
            ("rain", rain),
            ("snow", snow),
            ("priorWater", water),
            ("priorSnow", pack),
            ("priorDry", dry),
        ] {
            input[deposit::p_slot(name).unwrap()] = value;
        }
        let [wet, ice, age, impact] =
            deposit::sample(&input, ["water", "pack", "drySeconds", "impact"])
                .expect("Timeline.SurfaceStore");
        self.retained = [wet, ice, age];
        [wet, ice, impact, seconds].map(|v| v as f32)
    }
}

#[test]
fn seasonal_cover_tracks_hemisphere_and_supports_alpine_overrides() {
    let january = 1736899200.;
    let at = |latitude, minimum, season: &str| {
        let mut weather = Weather::at_site(january, 0., [latitude, 0.], [0.; 2], 0., 0.).unwrap();
        weather.kelvin = 263.15;
        landscape_season(&weather, 0., minimum, tests::season_choice(season))
    };
    let north = at(40., 0., "auto");
    let south = at(-40., 0., "auto");
    assert!(north[2] > 0.99 && north[3] < 0.);
    assert!(south[2] < 0.01 && south[3] > 3600.);
    assert!(at(0., 0., "auto")[3] > 4500.);
    assert_eq!(at(37.8, 1800., "auto")[3], 1800.);
    assert!(at(37.8, 1800., "winter")[3] < 0.);
    let spring = at(40., 0., "spring");
    let autumn = at(40., 0., "autumn");
    assert_eq!(&spring[..3], &[1., 0., 0.]);
    assert_eq!(&autumn[..3], &[0., 1., 0.]);
    assert!(spring[3] < 2850. && (3000. ..3600.).contains(&autumn[3]));
    assert_eq!(at(40., 0., "summer"), south);
    assert_eq!(at(-40., 0., "winter"), north);
}

#[test]
fn exposed_surfaces_hold_precipitation_for_twelve_hours_of_simulation_time() {
    let mut state = SurfaceStore::default();
    state.advance(0., 0., 0.);
    let wet = state.advance(60., 18., 0.)[0];
    assert!(wet > 0.95);
    assert_eq!(state.advance(60., 0., 0.), [wet, 0., 0., 60.]);
    assert_eq!(state.advance(60. + 21600., 0., 0.)[0], wet / 2.);
    assert_eq!(state.advance(60. + 43200., 0., 0.)[0], 0.);
    assert!(state.advance(0., 0., 2.2)[1] > 0.);
    assert!(state.advance(120., 0., 2.2)[1] > 0.95);
    assert_eq!(state.advance(0., 0., 0.), [0.; 4]);
}

/// Distance margins for renderers that handle ordered crossfades natively.
pub fn tree_fade() -> std::ops::Range<f32> {
    static MARGINS: std::sync::OnceLock<std::ops::Range<f32>> = std::sync::OnceLock::new();
    MARGINS
        .get_or_init(|| {
            let [start, end] =
                stand::sample(&[0.; 6], ["fadeStart", "fadeEnd"]).expect("SurfaceDetail.TreeRange");
            start as f32..end as f32
        })
        .clone()
}

/// Branch coverage and sway gain relative to the camera, in Y-up metres.
pub fn tree_range(eye: [f32; 3], root: [f32; 3]) -> (f32, f32) {
    let [x, y, z] = eye;
    let [e, u, s] = root;
    let [near, gain] = stand::sample(&[x, y, z, e, u, s].map(f64::from), ["nearTree", "gain"])
        .expect("SurfaceDetail.TreeRange");
    (near as f32, gain as f32)
}

/// East and south crown displacement per metre above an instanced tree's root.
pub fn tree_bend(seconds: f32, wind: [f32; 2], root: [f32; 2]) -> [f32; 2] {
    let [east, north] = wind;
    let [x, z] = root;
    tree::sample(
        &[seconds, east, north, x, z].map(f64::from),
        ["leanX", "leanZ"],
    )
    .expect("SurfaceDetail.TreeBend")
    .map(|n| n as f32)
}

/// Cache key for an ENU sun direction, low/middle/high cloud cover, storm strength and visibility.
pub fn reflection_key(sun: [f32; 3], layers: [f32; 4], range: f32) -> [f64; 8] {
    let [e, n, u] = sun.map(f64::from);
    let [low, middle, high, storm] = layers.map(f64::from);
    reflection_inputs::sample(
        &[e, n, u, low, middle, high, storm, range.into()],
        [
            "east",
            "north",
            "up",
            "lowCover",
            "middleCover",
            "highCover",
            "strength",
            "visibility",
        ],
    )
    .expect("OceanDome.ReflectionKey")
}

/// Reuse flag, width and height of the placed Earth sky reflection.
pub fn reflection_capture(now: f64, last: Option<f64>, storm: f64, unchanged: bool) -> [f64; 3] {
    let valid = last.is_some() && unchanged;
    reflection::sample(
        &[now, last.unwrap_or(now), storm, valid.into()],
        ["reuse", "width", "height"],
    )
    .expect("OceanDome.ReflectionCapture")
}

/// SI, with positive north/east degrees and water equivalent rates in mm/h.
#[derive(Debug, Clone, Copy)]
pub struct Weather {
    pub utc: f64,
    pub latitude: f64,
    pub longitude: f64,
    pub east: f64,
    pub north: f64,
    pub kelvin: f64,
    pub rain: f64,
    pub snow: f64,
    pub hail: f64,
    pub visibility: f64,
    pub layers: [f64; 3],
}

#[derive(Debug, Clone, Copy)]
pub struct Observation {
    pub speed: f64,
    pub bearing: f64,
    pub snow_mix: f64,
    pub precipitation: f64,
    pub cover: f64,
    pub storm: bool,
    pub range: f64,
    pub storm_strength: f64,
    pub rotation: [[f64; 3]; 3],
    /// ENU and brightness or illuminated fraction. Sun, Moon, then planets outward from Mercury, excluding Earth.
    pub bodies: [[f64; 4]; 9],
}

// Effective Modified Julian Dates, IERS Bulletin C (Leap_Second.dat).
// Outside the modern UTC table the nearest known TAI offset is an approximation.
fn tai_minus_utc(utc: f64) -> f64 {
    const DATES: [i32; 27] = [
        41499, 41683, 42048, 42413, 42778, 43144, 43509, 43874, 44239, 44786, 45151, 45516, 46247,
        47161, 47892, 48257, 48804, 49169, 49534, 50083, 50630, 51179, 53736, 54832, 56109, 57204,
        57754,
    ];
    10. + DATES.partition_point(|&mjd| f64::from(mjd - 40587) * 86400. <= utc) as f64
}

struct LocalSky {
    rotation: [[f64; 3]; 3],
    tdb: f64,
    latitude: f64,
    longitude: f64,
}

impl Weather {
    /// UTC epoch for a launch at this solver time and the forecast's sample boundary.
    pub fn forecast_clock(utc: f64, seconds: f64) -> Option<[f64; 2]> {
        use forecast_clock as model;
        let mut p = model::DEFAULT_P;
        p[model::p_slot("utc")?] = utc;
        p[model::p_slot("seconds")?] = seconds;
        let mut y = [0.; model::Y_LEN];
        model::refresh_algebraics(0., &mut y, &p).ok()?;
        Some([y[model::y_slot("epoch")?], y[model::y_slot("sampleTime")?]])
    }

    /// Site defaults at a committed simulation instant, before condition overrides.
    pub fn at_site(
        epoch: f64,
        seconds: f64,
        origin: [f64; 2],
        wind: [f64; 2],
        cover: f64,
        visibility: f64,
    ) -> Option<Self> {
        Self::at_elevation(epoch, seconds, origin, wind, cover, visibility, 0.)
    }

    pub fn at_elevation(
        epoch: f64,
        seconds: f64,
        [latitude, longitude]: [f64; 2],
        [east, north]: [f64; 2],
        cover: f64,
        visibility: f64,
        altitude_datum: f64,
    ) -> Option<Self> {
        use forecast_source as model;
        let mut p = model::DEFAULT_P;
        for (name, value) in [
            ("epoch", epoch),
            ("seconds", seconds),
            ("siteEast", east),
            ("siteNorth", north),
            ("siteCover", cover),
            ("siteVisibility", visibility),
            ("altitudeDatum", altitude_datum),
        ] {
            p[model::p_slot(name)?] = value;
        }
        let mut y = [0.; model::Y_LEN];
        model::refresh_algebraics(0., &mut y, &p).ok()?;
        let value = |key| model::y_slot(key).map(|i| y[i]);
        Some(Self {
            utc: value("utc")?,
            latitude,
            longitude,
            east: value("east")?,
            north: value("north")?,
            kelvin: value("kelvin")?,
            rain: value("rain")?,
            snow: value("snow")?,
            hail: value("hail")?,
            visibility: value("visibility")?,
            layers: [value("low")?, value("middle")?, value("high")?],
        })
    }

    pub fn observe(&self, ephemeris: Option<&Ephemeris>) -> Option<Observation> {
        self.observe_at(ephemeris, [0., 0.])
    }

    /// Camera offsets in metres east and north of the world's geographic origin.
    pub fn observe_at(
        &self,
        ephemeris: Option<&Ephemeris>,
        position: [f64; 2],
    ) -> Option<Observation> {
        let LocalSky {
            rotation,
            tdb,
            latitude,
            longitude,
        } = self.frame(position)?;
        let mut p = sample::DEFAULT_P;
        for (name, value) in [
            ("east", self.east),
            ("north", self.north),
            ("rain", self.rain),
            ("snow", self.snow),
            ("hail", self.hail),
            ("visibility", self.visibility),
            ("low", self.layers[0]),
            ("middle", self.layers[1]),
            ("high", self.layers[2]),
            ("utc", self.utc),
            ("latitude", latitude),
            ("longitude", longitude),
        ] {
            p[sample::p_slot(name)?] = value;
        }
        let mut y = [0.; sample::Y_LEN];
        sample::refresh_algebraics(0., &mut y, &p).ok()?;
        let read = |key| sample::y_slot(key).map(|i| y[i]);
        let mut bodies = [[0.; 4]; 9];
        bodies[0] = [read("sunEast")?, read("sunNorth")?, read("sunUp")?, 1.];
        if let Some(positions) = ephemeris.and_then(|e| e.bodies(tdb, &rotation)) {
            bodies = positions;
        }
        Some(Observation {
            speed: read("speed")?,
            bearing: read("bearing")?,
            snow_mix: read("snowMix")?,
            precipitation: read("precipitationGain")?,
            cover: read("cloudCover")?,
            storm: read("storm")? > 0.5,
            range: read("opticalRange")?,
            storm_strength: read("stormStrength")?,
            rotation,
            bodies,
        })
    }

    fn frame(&self, [east, north]: [f64; 2]) -> Option<LocalSky> {
        let mut p = frame::DEFAULT_P;
        for (name, value) in [
            ("utc", self.utc),
            ("latitude", self.latitude),
            ("longitude", self.longitude),
            ("east_m", east),
            ("north_m", north),
            ("ut1MinusUtc", 0.),
            ("taiMinusUtc", tai_minus_utc(self.utc)),
        ] {
            p[frame::p_slot(name)?] = value;
        }
        let mut y = [0.; frame::Y_LEN];
        frame::refresh_algebraics(0., &mut y, &p).ok()?;
        let read = |key| frame::y_slot(key).map(|i| y[i]);
        Some(LocalSky {
            rotation: [
                [read("eastX")?, read("eastY")?, read("eastZ")?],
                [read("northX")?, read("northY")?, read("northZ")?],
                [read("upX")?, read("upY")?, read("upZ")?],
            ],
            tdb: read("tdb")?,
            latitude: read("observerLat")?,
            longitude: read("observerLon")?,
        })
    }
}

#[cfg(test)]
mod tests;
