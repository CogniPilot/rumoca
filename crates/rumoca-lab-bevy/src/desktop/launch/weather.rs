//! The desktop camera consumes the same packed observation as the WebGPU viewers.
use super::{Catalog, Picker, Screen, live::Runtime};
use bevy::{
    asset::RenderAssetUsages,
    image::{CompressedImageFormats, ImageSampler, ImageType},
    prelude::*,
};
use rumoca_lab::actions::{Id, sky_choice};
use rumoca_lab::earth::{CloudTravel, Ephemeris, Lighting, Observation, StarField, Weather};
use rumoca_lab_bevy::earth::EarthView;
use serde::Deserialize;
use std::{borrow::Cow, collections::BTreeMap, fs, path::Path, time::SystemTime};

#[derive(Deserialize, Clone)]
#[serde(rename_all = "camelCase")]
pub(super) struct Site {
    pub orbital_zoom: bool,
    ground_lights: String,
    pub latitude: f64,
    pub longitude: f64,
    east: f64,
    north: f64,
    visibility: f64,
    cloud_base: f32,
    cloud_top: f32,
    cover: f64,
}

pub(super) fn sites() -> &'static BTreeMap<String, Site> {
    static SITES: std::sync::LazyLock<BTreeMap<String, Site>> = std::sync::LazyLock::new(|| {
        serde_json::from_str(include_str!(concat!(
            env!("OUT_DIR"),
            "/packages/lab/viewer/earth-sites.json"
        )))
        .expect("generated Earth site list")
    });
    &SITES
}

impl Site {
    fn apply_wind(&mut self, speed: &str, from: &str) {
        let input = |s: &str| s.parse::<f64>().ok().filter(|v| v.is_finite());
        [self.east, self.north] = rumoca_lab::instruments::wind_settings(
            [self.east, self.north],
            input(speed),
            input(from),
        );
    }
}

#[derive(Default)]
pub(super) struct Observer {
    travel: CloudTravel,
    beams: super::beams::Beams,
    lamps: super::ground_lights::GroundLights,
    clock: ForecastClock,
    catalog_day: Option<i64>,
    loaded: bool,
    ephemeris: Option<Ephemeris>,
}

#[derive(Default)]
struct ForecastClock {
    launch: Option<(usize, usize, usize, usize)>,
    reset: u32,
    previous: f64,
    epoch: f64,
}

impl ForecastClock {
    fn sample(
        &mut self,
        picker: &Picker,
        seconds: f64,
        now: impl FnOnce() -> f64,
    ) -> Option<[f64; 2]> {
        let launch = (picker.world, picker.entity, picker.point, picker.fidelity);
        // A reset request can precede the first committed frame of the new run.
        let restart = self.launch != Some(launch)
            || seconds < self.previous
            || (seconds == 0. && self.reset != picker.overlay.reset);
        let utc = if restart { now() } else { self.epoch };
        let [epoch, sample] = Weather::forecast_clock(utc, seconds)?;
        if restart {
            self.launch = Some(launch);
            self.reset = picker.overlay.reset;
            self.epoch = epoch;
        }
        self.previous = seconds;
        Some([self.epoch, sample])
    }
}

fn system_utc() -> f64 {
    SystemTime::now()
        .duration_since(SystemTime::UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs_f64()
}

fn read(root: &Path, name: &str) -> Option<Vec<u8>> {
    fs::read(root.join(name))
        .map_err(|e| warn!("Sky resource {name}: {e}"))
        .ok()
}

fn sky_asset(assets: Option<&Path>, name: &str, fallback: &'static [u8]) -> Cow<'static, [u8]> {
    assets
        .and_then(|root| read(root, name))
        .map_or(Cow::Borrowed(fallback), Cow::Owned)
}

fn star_atlas(bytes: &[u8]) -> Option<Vec<u8>> {
    let image = Image::from_buffer(
        bytes,
        ImageType::Extension("png"),
        CompressedImageFormats::NONE,
        false,
        ImageSampler::default(),
        RenderAssetUsages::default(),
    )
    .ok()?;
    if image.width() != 192 || image.height() != 96 {
        return None;
    }
    image.data.filter(|pixels| pixels.len() == 192 * 96 * 4)
}

impl Observer {
    fn load(&mut self, c: &Catalog, view: &mut EarthView, utc: f64) {
        let assets = c
            .host
            .assets
            .as_ref()
            .map(|p| p.join("astronomy"))
            .filter(|dir| dir.is_dir());
        if !self.loaded {
            self.loaded = true;
            view.set_field(&rumoca_lab::earth::cloud_volume());
            let source = c
                .host
                .root
                .join("modelica/packs/RumPakStd/Resources/Astronomy");
            self.ephemeris = read(assets.as_deref().unwrap_or(&source), "de440s.bsp")
                .and_then(Ephemeris::from_de440s);
            let sky = assets
                .as_deref()
                .and_then(|dir| read(dir, "starmap.png"))
                .and_then(|bytes| star_atlas(&bytes))
                .or_else(|| {
                    star_atlas(include_bytes!(concat!(
                        env!("OUT_DIR"),
                        "/modelica/packs/RumPakStd/Resources/Astronomy/starmap.png"
                    )))
                });
            if let Some(map) = sky {
                view.set_atlas(&map);
                view.frame[5].z = 1.;
            }
        }
        let day = (utc / 86400.).floor() as i64;
        if self.catalog_day == Some(day) {
            return;
        }
        self.catalog_day = Some(day);
        let stars = sky_asset(
            assets.as_deref(),
            "hipparcos.bin",
            include_bytes!(concat!(
                env!("OUT_DIR"),
                "/modelica/packs/RumPakStd/Resources/Astronomy/hipparcos.bin"
            )),
        );
        if let Some(field) = StarField::from_hipparcos(&stars, utc) {
            let data: Vec<u8> = field
                .texels
                .as_flattened()
                .iter()
                .flat_map(|f| f.to_le_bytes())
                .collect();
            view.set_catalog(
                StarField::WIDTH as u32,
                (field.texels.len() / StarField::WIDTH) as u32,
                &data,
            );
            view.frame[5].y = 1.;
        }
    }
}

fn write_sky(view: &mut EarthView, lighting: Lighting, observation: &Observation) {
    let light = lighting.0.map(|v| v as f32);
    let out = &mut view.frame;
    out[1] = Vec3::from_slice(&light).extend(1.);
    out[2] = Vec4::from_slice(&light[3..]);
    out[6].w = light[7];
    out[62] = Vec3::from_slice(&light[8..]).extend(0.);
    for (slot, row) in out[8..11].iter_mut().zip(observation.rotation) {
        *slot = Vec3::from_array(row.map(|x| x as f32)).extend(0.);
    }
    for (slot, body) in out[11..18].iter_mut().zip(&observation.bodies[2..]) {
        *slot = Vec4::from_array(body.map(|x| x as f32));
    }
}

fn underwater(eye: Vec3, surface: Option<&rumoca_lab::water::Surface>, level: Option<f32>) -> bool {
    if let Some(surface) = surface
        && let Some(clearance) = rumoca_lab::earth::water_eye_height(
            eye.x.into(),
            (-eye.z).into(),
            eye.y.into(),
            surface.tide,
            rumoca_lab::water::SPACING,
            &surface.swell,
            &surface.tile,
        )
    {
        return clearance < 0.;
    }
    level.is_some_and(|height| eye.y < height)
}

pub(super) fn update(
    s: Res<Picker>,
    c: Res<Catalog>,
    mut runtime: ResMut<Runtime>,
    level: Res<rumoca_lab_bevy::renderer::WaterLevel>,
    camera: Single<(&Camera, &Projection, &Transform), With<super::SimulationCamera>>,
    mut view: ResMut<EarthView>,
    mut observer: Local<Observer>,
) {
    let Some(mut site) = sites()
        .get(&c.worlds[s.world].model)
        .cloned()
        .filter(|_| s.screen == Screen::Running)
    else {
        observer.travel = CloudTravel::default();
        observer.clock = ForecastClock::default();
        if view.frame[1].w != 0. {
            view.frame[1].w = 0.;
        }
        return;
    };
    let settings = &s.overlay.preferences;
    site.apply_wind(settings.value(Id::Wind), settings.value(Id::WindFrom));
    let sea_state = settings
        .value(Id::Waves)
        .parse()
        .or_else(|_| Id::Waves.widget().initial_value.parse())
        .expect("Modelica sea state default");
    runtime.environment.update(site.east, site.north, sea_state);
    let t = runtime.time;
    let Some([epoch, sample]) = observer.clock.sample(&s, t, system_utc) else {
        return;
    };
    let Some(mut weather) = Weather::at_site(
        epoch,
        sample,
        [site.latitude, site.longitude],
        [site.east, site.north],
        site.cover,
        site.visibility,
    ) else {
        return;
    };
    observer.load(&c, &mut view, weather.utc);
    let eye = camera.2.translation;
    if let Some(profile) = rumoca_lab::actions::weather_profile(settings.value(Id::Conditions)) {
        weather.layers = [profile.low, profile.middle, profile.high];
        weather.visibility = profile.visibility;
        weather.rain = profile.rain;
        weather.snow = profile.snow;
        weather.hail = profile.hail;
    }
    let Some(sample) =
        weather.observe_at(observer.ephemeris.as_ref(), [eye.x as f64, -eye.z as f64])
    else {
        return;
    };
    let Some(choice) = sky_choice(settings.value(Id::Sky)) else {
        return;
    };
    let quality = match settings.value(Id::Quality) {
        "low" => 0.,
        "high" => 2.,
        _ => 1.,
    };
    let [east, north, up, _] = sample.bodies[0];
    let Some(light) = Lighting::evaluate(
        choice.preset,
        t,
        sample.storm_strength,
        [east, north, up],
        sample.bodies[1],
    ) else {
        return;
    };
    let Some([haze, clock]) = light.star_exposure(sample.range, t) else {
        return;
    };
    let out = &mut view.frame;
    out[0] = eye.extend(clock as f32);
    out[3] =
        Vec3::from_array(weather.layers.map(|v| v as f32)).extend(sample.storm_strength as f32);
    out[4] = Vec4::new(site.cloud_base, site.cloud_top, eye.y, haze as f32);
    out[5].x = 1.;
    out[5].w = quality;
    out[6] = Vec4::new(sample.range as f32, site.east as f32, site.north as f32, 0.);
    let ([dx, dy], [bearing, flash]) =
        observer
            .travel
            .advance(t, [site.east, site.north], sample.storm_strength);
    out[7] = Vec4::new(dx, dy, 0., 0.);
    out[61].x = bearing;
    out[61].y = flash;
    out[60] = Vec4::new(
        weather.rain as f32,
        weather.snow as f32,
        weather.hail as f32,
        t as f32,
    );
    write_sky(&mut view, light, &sample);
    view.frame[62].w = f32::from(underwater(eye, runtime.surface.as_ref(), level.0));
    observer
        .lamps
        .draw(&c, &site.ground_lights, &mut view, *camera);
    observer
        .beams
        .write(&c.entities[s.entity].model, &runtime, &mut view);
    super::volumes::write(
        &c.entities[s.entity].model,
        &runtime,
        &mut view,
        camera.1,
        camera.2,
    );
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn forecast_anchors_at_launch_and_tracks_only_committed_time_until_restart() {
        let mut picker = Picker::default();
        let mut clock = ForecastClock::default();
        let utc = |clock: &mut ForecastClock, picker: &Picker, time, now| {
            let [epoch, sample] = clock.sample(picker, time, || now).unwrap();
            Weather::at_site(epoch, sample, [42., -67.], [0.; 2], 0.45, 24_000.)
                .unwrap()
                .utc
        };
        let start = 1_704_067_200.;
        assert_eq!(utc(&mut clock, &picker, 125., start), start);
        picker.paused = true;
        assert_eq!(utc(&mut clock, &picker, 125., start + 60.), start);
        picker.paused = false;
        assert_eq!(utc(&mut clock, &picker, 127., start + 62.), start + 2.);

        picker.overlay.reset += 1;
        assert_eq!(utc(&mut clock, &picker, 127., start + 80.), start + 2.);
        assert_eq!(utc(&mut clock, &picker, 0., start + 81.), start + 81.);
        picker.overlay.reset += 1;
        assert_eq!(utc(&mut clock, &picker, 0., start + 90.), start + 90.);
        picker.point += 1;
        assert_eq!(utc(&mut clock, &picker, 0., start + 95.), start + 95.);
        assert_eq!(utc(&mut clock, &picker, 1., start + 99.), start + 96.);
        picker.entity += 1;
        assert_eq!(utc(&mut clock, &picker, 1., start + 104.), start + 104.);
        picker.world += 1;
        assert_eq!(utc(&mut clock, &picker, 1., start + 109.), start + 109.);
    }

    #[test]
    fn incident_wave_overrides_the_datum_at_the_y_up_camera() {
        let mut surface = rumoca_lab::water::Surface {
            tide: 0.25,
            swell: [0.; 4],
            tile: vec![0.; rumoca_lab::water::CELLS],
            wake: Vec::new(),
            release: None,
        };
        let eye = Vec3::new(-2., 0.5, -2.);
        assert!(!underwater(eye, None, Some(0.25)));
        surface.tile[2 * rumoca_lab::water::SIDE - 1] = 0.5;
        assert!(underwater(eye, Some(&surface), Some(0.25)));
        assert!(!underwater(eye.with_z(2.), Some(&surface), Some(0.25)));
        assert!(underwater(eye, None, Some(0.75)));
    }

    #[test]
    fn stellar_extinction_and_scintillation_follow_the_compiled_sky() {
        let sky = Lighting([0.; 11]);
        let [haze, clock] = sky.star_exposure(30_000., 121.25).unwrap();
        assert_eq!([haze, clock], [0., 1.25]);
        let [haze, clock] = sky.star_exposure(100., 240.).unwrap();
        assert_eq!([haze, clock], [5., 0.]);
    }

    #[test]
    fn override_preserves_unspecified_wind_and_accumulated_travel() {
        let mut site = sites().values().next().unwrap().clone();
        site.east = 3.;
        site.north = 4.;
        site.apply_wind("10", "site");
        assert!((site.east - 6.).abs() + (site.north - 8.).abs() < 1e-10);
        site.apply_wind("site", "90");
        assert!((site.east + 10.).abs() + site.north.abs() < 1e-10);
        let mut travel = CloudTravel::default();
        assert_eq!(travel.advance(0., [0., 1.], 1.), ([0.; 2], [0., 1.]));
        travel.advance(4., [0., 1.], 0.);
        assert_eq!(travel.advance(5., [1., 0.], 0.).0, [1., 4.]);
        assert_eq!(travel.advance(5., [20., 40.], 0.).0, [1., 4.]);
        assert_eq!(travel.advance(0., [1., 0.], 0.).0, [0.; 2]);
    }
}
