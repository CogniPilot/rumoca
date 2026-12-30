use super::light;

#[allow(dead_code, non_snake_case)]
mod exposure {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/exposure.rs"));
}

#[allow(dead_code, non_snake_case)]
mod cloud_travel {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/cloud_travel.rs"));
}

#[allow(dead_code, non_snake_case)]
mod sky_style {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/sky_style.rs"));
}

#[allow(dead_code, non_snake_case)]
mod variate {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/earth/generated/variate.rs"));
}

/// Periodic moisture texture shared with the flight and weather materials.
pub fn cloud_volume() -> Vec<u8> {
    use variate as model;
    let seed = model::p_slot("seed").unwrap();
    let reset = model::p_slot("restartCloud").unwrap();
    let next = model::y_slot("nextSeed").unwrap();
    let byte = model::y_slot("octet").unwrap();
    let mut p = model::DEFAULT_P;
    let mut y = [0.; model::Y_LEN];
    p[seed] = 0.;
    p[reset] = 1.;
    let mut data = vec![0; 64 * 64 * 64];
    for cell in &mut data {
        model::refresh_algebraics(0., &mut y, &p).expect("volume variate");
        p[seed] = y[next];
        p[reset] = 0.;
        *cell = y[byte] as u8;
    }
    data
}

#[test]
fn moisture_matches_the_web_texture() {
    let data = cloud_volume();
    assert_eq!(&data[..6], &[78, 143, 6, 204, 33, 190]);
    assert_eq!(&data[data.len() - 6..], &[32, 63, 93, 81, 147, 98]);
    assert_eq!(data.iter().copied().map(u32::from).sum::<u32>(), 33_475_885);
}

/// Previous committed weather sample, retained across camera and renderer changes.
#[derive(Default)]
pub struct CloudTravel {
    previous: Option<f64>,
    drift: [f64; 2],
}

impl CloudTravel {
    /// Displacement in ENU metres, then the current strike bearing and intensity.
    pub fn advance(&mut self, seconds: f64, wind: [f64; 2], storm: f64) -> ([f32; 2], [f32; 2]) {
        use cloud_travel as model;
        let mut p = model::DEFAULT_P;
        for (name, value) in [
            ("seconds", seconds),
            (
                "previous",
                self.previous.replace(seconds).unwrap_or(seconds),
            ),
            ("priorEast", self.drift[0]),
            ("priorNorth", self.drift[1]),
            ("east", wind[0]),
            ("north", wind[1]),
            ("storm", storm),
        ] {
            p[model::p_slot(name).unwrap()] = value;
        }
        let mut y = [0.; model::Y_LEN];
        model::refresh_algebraics(0., &mut y, &p).expect("Session.CloudTravel bindings");
        let field = |name| y[model::y_slot(name).unwrap()];
        self.drift = ["driftEast", "driftNorth"].map(field);
        let flash = ["strikeBearing", "flash"].map(field);
        (self.drift.map(|v| v as f32), flash.map(|v| v as f32))
    }
}

/// sRGB backdrop and directional light for the current solar elevation.
pub struct SkyStyle {
    pub daylight: f32,
    pub backdrop: [f32; 3],
    pub lamp: [f32; 3],
}

impl SkyStyle {
    pub fn sample(sun_up: f32, warm: f32, visibility: f32) -> Self {
        use sky_style as model;
        let mut p = model::DEFAULT_P;
        for (name, value) in [
            ("sunUp", sun_up),
            ("warm", warm),
            ("visibility", visibility),
        ] {
            p[model::p_slot(name).unwrap()] = value.into();
        }
        let mut y = [0.; model::Y_LEN];
        model::refresh_algebraics(0., &mut y, &p).expect("Session.SkyStyle bindings");
        let field = |name| y[model::y_slot(name).unwrap()] as f32;
        Self {
            daylight: field("daylight"),
            backdrop: ["skyRed", "skyGreen", "skyBlue"].map(field),
            lamp: ["lampRed", "lampGreen", "lampBlue"].map(field),
        }
    }
}

/// ENU directions, illuminated fraction and the linear illumination of a scene.
pub struct Lighting(pub [f64; 11]);

impl Lighting {
    /// Aerosol extinction at zenith and seconds into the scintillation loop.
    pub fn star_exposure(&self, range_m: f64, seconds: f64) -> Option<[f64; 2]> {
        let mut p = exposure::DEFAULT_P;
        p[exposure::p_slot("sunUp")?] = self.0[2];
        p[exposure::p_slot("opticalRange")?] = range_m;
        p[exposure::p_slot("seconds")?] = seconds;
        let mut y = [0.; exposure::Y_LEN];
        exposure::refresh_algebraics(0., &mut y, &p).ok()?;
        Some([
            y[exposure::y_slot("haze")?],
            y[exposure::y_slot("phaseSeconds")?],
        ])
    }

    pub fn evaluate(
        mode: u8,
        time: f64,
        storm: f64,
        sun: [f64; 3],
        moon: [f64; 4],
    ) -> Option<Self> {
        let mut params = light::DEFAULT_P;
        for (key, value) in [
            ("preset", f64::from(mode)),
            ("clock_s", time),
            ("storm", storm),
            ("sunE", sun[0]),
            ("sunN", sun[1]),
            ("sunU", sun[2]),
            ("moonE", moon[0]),
            ("moonN", moon[1]),
            ("moonU", moon[2]),
            ("fraction", moon[3]),
        ] {
            params[light::p_slot(key)?] = value;
        }
        let mut y = [0.; light::Y_LEN];
        light::refresh_algebraics(0., &mut y, &params).ok()?;
        let mut result = [0.; 11];
        for (value, key) in result.iter_mut().zip([
            "east",
            "north",
            "up",
            "lunarEast",
            "lunarNorth",
            "lunarUp",
            "phase",
            "moonlight",
            "direct",
            "fill",
            "warm",
        ]) {
            *value = y[light::y_slot(key)?];
        }
        Some(Self(result))
    }
}
