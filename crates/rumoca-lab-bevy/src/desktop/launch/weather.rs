//! The desktop camera consumes the same packed observation as the WebGPU viewers.
use super::{Catalog, Picker, Screen, live::Runtime, preferences::Preferences};
use bevy::{
    asset::RenderAssetUsages,
    ecs::system::SystemParam,
    image::{CompressedImageFormats, ImageSampler, ImageType},
    prelude::*,
};
use rumoca_lab::actions::{Id, sky_choice};
use rumoca_lab::earth::{CloudTravel, Ephemeris, Lighting, Observation, StarField, Weather};
use rumoca_lab::forecast::Forecast;
use rumoca_lab_bevy::earth::EarthView;
use serde::Deserialize;
use std::{borrow::Cow, collections::BTreeMap, fs, path::Path, time::SystemTime};

super::view::camera!(
    precipitation_shelter,
    f32,
    [
        east, north, up, originE, originN, base, u, v, width, depth, height
    ],
    [inside, nearby]
);

#[derive(Deserialize, Clone)]
#[serde(rename_all = "camelCase")]
pub(super) struct Site {
    pub orbital_zoom: bool,
    ground_lights: String,
    pub latitude: f64,
    pub longitude: f64,
    #[serde(default)]
    winter_snowline: f64,
    #[serde(default)]
    altitude_datum: f64,
    east: f64,
    north: f64,
    gustiness: f64,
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

fn staged_sites(assets: Option<&Path>) -> rumoca_lab_bevy::Result<BTreeMap<String, Site>> {
    let Some(sim) = assets.and_then(Path::parent) else {
        return Ok(BTreeMap::new());
    };
    let path = sim.join("earth-sites.json");
    let bytes = match fs::read(&path) {
        Ok(bytes) => bytes,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(BTreeMap::new()),
        Err(e) => return Err(format!("{}: {e}", path.display()).into()),
    };
    let staged: BTreeMap<String, Site> =
        serde_json::from_slice(&bytes).map_err(|e| format!("{}: {e}", path.display()))?;
    for (world, site) in &staged {
        if !site.valid() {
            return Err(format!("{}: invalid Earth site for {world}", path.display()).into());
        }
    }
    Ok(staged)
}

pub(super) fn bind_sites(
    worlds: &mut [super::catalog::Item],
    assets: Option<&Path>,
) -> rumoca_lab_bevy::Result<()> {
    let mut staged = staged_sites(assets)?;
    for world in worlds {
        world.site = staged
            .remove(&world.model)
            .or_else(|| sites().get(&world.model).cloned());
    }
    Ok(())
}

impl Site {
    fn valid(&self) -> bool {
        (-90.0..=90.).contains(&self.latitude)
            && (-180.0..=180.).contains(&self.longitude)
            && (0.0..=1.).contains(&self.gustiness)
            && (0.0..=1.).contains(&self.cover)
            && self.winter_snowline >= 0.
            && self.altitude_datum.is_finite()
            && self.cloud_base.is_finite()
            && self.cloud_top.is_finite()
            && self
                .ground_lights
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b"_-".contains(&b))
    }

    fn sample(
        &self,
        seconds: f64,
        settings: &Preferences,
        pinned: Option<&Pinned>,
        clock: impl FnOnce() -> Option<[f64; 2]>,
    ) -> Option<Weather> {
        let origin = [self.latitude, self.longitude];
        let quick = |weather: &mut Weather| {
            let input = |id| {
                settings
                    .value(id)
                    .parse::<f64>()
                    .ok()
                    .filter(|v| v.is_finite())
            };
            [weather.east, weather.north] = rumoca_lab::instruments::wind_settings(
                [weather.east, weather.north],
                input(Id::Wind),
                input(Id::WindFrom),
            );
            if let Some(profile) =
                rumoca_lab::actions::weather_profile(settings.value(Id::Conditions))
            {
                weather.layers = [profile.low, profile.middle, profile.high];
                weather.visibility = profile.visibility;
                weather.rain = profile.rain;
                weather.snow = profile.snow;
                weather.hail = profile.hail;
            }
        };
        let mut weather = if let Some(pinned) = pinned {
            pinned.0.at(seconds, origin, quick)?
        } else {
            let [epoch, sample] = clock()?;
            let mut weather = Weather::at_elevation(
                epoch,
                sample,
                origin,
                [self.east, self.north],
                self.cover,
                self.visibility,
                self.altitude_datum,
            )?;
            quick(&mut weather);
            weather
        };
        [weather.east, weather.north] = rumoca_lab::instruments::wind_sample(
            [weather.east, weather.north],
            seconds,
            self.gustiness,
        );
        Some(weather)
    }
}

#[derive(Resource)]
pub(super) struct Pinned(Forecast);

impl Pinned {
    pub(super) fn load(path: &Path) -> rumoca_lab_bevy::Result<Self> {
        let bytes = fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
        let forecast =
            serde_json::from_slice(&bytes).map_err(|e| format!("{}: {e}", path.display()))?;
        Ok(Self(forecast))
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

#[derive(SystemParam)]
pub(super) struct WeatherInput<'w> {
    picker: Res<'w, Picker>,
    catalog: Res<'w, Catalog>,
    pinned: Option<Res<'w, Pinned>>,
}

impl WeatherInput<'_> {
    fn sample(
        &self,
        runtime: &mut Runtime,
        observer: &mut Observer,
        view: &mut ResMut<EarthView>,
    ) -> Option<(&Site, Weather)> {
        let s = &self.picker;
        let Some(site) = self.catalog.worlds[s.world]
            .site
            .as_ref()
            .filter(|_| s.screen == Screen::Running)
        else {
            observer.travel = CloudTravel::default();
            observer.clock = ForecastClock::default();
            if view.frame[1].w != 0. {
                view.frame[1].w = 0.;
            }
            return None;
        };
        let settings = &s.overlay.preferences;
        let sea_state = settings
            .value(Id::Waves)
            .parse()
            .or_else(|_| Id::Waves.widget().initial_value.parse())
            .expect("Modelica sea state default");
        let t = runtime.time;
        let weather = site.sample(t, settings, self.pinned.as_deref(), || {
            observer.clock.sample(s, t, system_utc)
        })?;
        runtime
            .environment
            .update(weather.east, weather.north, sea_state);
        observer.load(&self.catalog, view, weather.utc);
        view.season = Vec4::from_array(rumoca_lab::earth::landscape_season(
            &weather,
            site.altitude_datum,
            site.winter_snowline,
            Id::Season.widget().choice_index(settings.value(Id::Season)),
        ));
        Some((site, weather))
    }
}

pub(super) fn update(
    input: WeatherInput,
    mut runtime: ResMut<Runtime>,
    level: Res<rumoca_lab_bevy::renderer::WaterLevel>,
    camera: Single<(&Camera, &Projection, &Transform), With<super::SimulationCamera>>,
    mut view: ResMut<EarthView>,
    mut observer: Local<Observer>,
) {
    let Some((site, weather)) = input.sample(&mut runtime, &mut observer, &mut view) else {
        return;
    };
    let s = &input.picker;
    let c = &input.catalog;
    let settings = &s.overlay.preferences;
    let t = runtime.time;
    let eye = camera.2.translation;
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
    out[6] = Vec4::new(
        sample.range as f32,
        weather.east as f32,
        weather.north as f32,
        0.,
    );
    let ([dx, dy], [bearing, flash]) =
        observer
            .travel
            .advance(t, [weather.east, weather.north], sample.storm_strength);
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
    if weather.rain > 0. || weather.snow > 0. || weather.hail > 0. {
        view.set_shelters(c.worlds[s.world].shelters.iter().filter_map(|&volume| {
            let [e, n, z, u, v, w, d, h] = volume;
            let hit = precipitation_shelter::project(eye.x, -eye.z, eye.y, e, n, z, u, v, w, d, h);
            (hit.nearby > 0.).then_some((hit.inside > 0., volume))
        }));
    }
    view.frame[62].w = f32::from(underwater(eye, runtime.surface.as_ref(), level.0));
    observer
        .lamps
        .draw(c, &site.ground_lights, &mut view, *camera);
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

    fn staged_site() -> serde_json::Value {
        serde_json::json!({
            "latitude": 40.5, "longitude": -86.25, "orbitalZoom": false,
            "groundLights": "survey-1", "east": 3.4, "north": 1.6, "gustiness": 1.,
            "visibility": 24000., "cloudBase": 1050., "cloudTop": 2300., "cover": 0.45
        })
    }

    #[test]
    fn staged_sites_bind_by_model_and_resolve_the_sibling_lamp_atlas() {
        use super::super::{ground_lights, options::Options, planet};
        use clap::Parser;
        let sim = tempfile::tempdir().unwrap();
        let assets = sim.path().join("assets");
        let mut host = Options::parse_from(["rumoca-lab-bevy"]).host;
        host.assets = Some(assets.clone());
        let mut catalog = Catalog {
            host,
            worlds: vec![default(), default(), default()],
            entities: Vec::new(),
        };
        catalog.worlds[0].model = "Pack.Worlds.Survey.World".into();
        catalog.worlds[1].model = "RumPakStd.Worlds.Ocean.World".into();
        catalog.worlds[2].model = "RumPakStd.Worlds.Farm.World".into();
        bind_sites(&mut catalog.worlds, Some(&assets)).unwrap();
        assert!(catalog.worlds[0].site.is_none());
        assert!(planet::available(&catalog.worlds[1]));
        let registry = serde_json::json!({
            "Pack.Worlds.Survey.World": staged_site(),
            "RumPakStd.Worlds.Ocean.World": staged_site()
        });
        fs::write(sim.path().join("earth-sites.json"), registry.to_string()).unwrap();
        fs::create_dir(sim.path().join("ground-lights")).unwrap();
        fs::write(sim.path().join("ground-lights/survey-1.bin"), [1, 2]).unwrap();
        bind_sites(&mut catalog.worlds, Some(&assets)).unwrap();
        let site = catalog.worlds[0].site.as_ref().unwrap();
        assert_eq!([site.east, site.north], [3.4, 1.6]);
        assert_eq!(
            ground_lights::survey(&catalog, &site.ground_lights),
            Some(vec![1, 2])
        );
        assert!(!planet::available(&catalog.worlds[1]));
        assert!(catalog.worlds[2].site.is_some());
    }

    #[test]
    fn staged_sites_reject_invalid_coordinates_and_lamp_paths() {
        let sim = tempfile::tempdir().unwrap();
        let assets = sim.path().join("assets");
        for (field, value) in [
            ("latitude", 91.into()),
            ("groundLights", "../escape".into()),
        ] {
            let mut site = staged_site();
            site[field] = value;
            let registry = serde_json::json!({"Pack.Worlds.Survey.World": site});
            fs::write(sim.path().join("earth-sites.json"), registry.to_string()).unwrap();
            assert!(staged_sites(Some(&assets)).is_err());
        }
    }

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
        site.gustiness = 0.;
        let mut settings = Preferences::default();
        settings.select(Id::Wind, "9");
        let before = site.sample(0., &settings, None, || Some([0., 0.])).unwrap();
        assert!((before.east - 5.4).abs() + (before.north - 7.2).abs() < 1e-10);
        settings.select(Id::WindFrom, "90");
        let after = site.sample(0., &settings, None, || Some([0., 0.])).unwrap();
        assert!((after.east + 9.).abs() + after.north.abs() < 1e-10);
        let mut travel = CloudTravel::default();
        assert_eq!(travel.advance(0., [0., 1.], 1.), ([0.; 2], [0., 1.]));
        travel.advance(4., [0., 1.], 0.);
        assert_eq!(travel.advance(5., [1., 0.], 0.).0, [1., 4.]);
        assert_eq!(travel.advance(5., [20., 40.], 0.).0, [1., 4.]);
        assert_eq!(travel.advance(0., [1., 0.], 0.).0, [0.; 2]);
    }

    #[test]
    fn browser_file_replays_observations_and_edits_before_gusts() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/weather-replay.json");
        let pinned = Pinned::load(&path).unwrap();
        let mut site: Site = serde_json::from_value(staged_site()).unwrap();
        let mut settings = Preferences::default();
        settings.select(Id::Wind, "9");
        let sample = |site: &Site, t| {
            site.sample(t, &settings, Some(&pinned), || panic!("read host clock"))
                .unwrap()
        };
        site.gustiness = 0.;
        for (time, east, north, rain, visibility) in [
            (0., 5.4, 7.2, 0., 24000.),
            (10. - 1e-10, 8., 7.2, 0., 24000.),
            (20., 8., 7.2, 18., 950.),
            (30., -5.4, 7., 5., 950.),
            (45., -5.4, 7., 0., 12000.),
            (0., 5.4, 7.2, 0., 24000.),
        ] {
            let weather = sample(&site, time);
            assert_eq!(weather.utc, 1783011600. + time);
            assert!((weather.east - east).abs() + (weather.north - north).abs() < 1e-10);
            assert_eq!([weather.rain, weather.visibility], [rain, visibility]);
        }
        site.gustiness = 0.5;
        let weather = sample(&site, 30.);
        let [east, north] = rumoca_lab::instruments::wind_sample([-5.4, 7.], 30., 0.5);
        assert!((weather.east - east).abs() + (weather.north - north).abs() < 1e-10);
    }

    #[test]
    fn reports_before_first_utc_use_legacy_defaults_and_quick_conditions() {
        let mut file: serde_json::Value =
            serde_json::from_str(include_str!("../../../tests/weather-replay.json")).unwrap();
        file["epoch"] = serde_json::json!(1783011590);
        file["frames"][0]["values"]
            .as_object_mut()
            .unwrap()
            .remove("visibility");
        let pinned = Pinned(serde_json::from_value(file).unwrap());
        let site: Site = serde_json::from_value(staged_site()).unwrap();
        let mut settings = Preferences::default();
        let sample = |settings: &Preferences, t| {
            site.sample(t, settings, Some(&pinned), || panic!("read host clock"))
                .unwrap()
        };
        let report = sample(&settings, 0.);
        assert_eq!(report.layers, [0.15, 0.1, 0.]);
        assert_eq!([report.visibility, report.hail], [24000., 0.]);
        settings.select(Id::Conditions, "snow");
        let snowy = sample(&settings, 0.);
        assert_eq!([snowy.snow, snowy.visibility], [2.2, 2500.]);
        let edited = sample(&settings, 30.);
        assert_eq!(
            [edited.rain, edited.snow, edited.visibility],
            [5., 2.2, 2500.]
        );
    }

    #[test]
    fn invalid_observations_and_edits_are_rejected_at_load() {
        let file: serde_json::Value =
            serde_json::from_str(include_str!("../../../tests/weather-replay.json")).unwrap();
        for (pointer, value) in [
            ("/version", serde_json::json!(2)),
            ("/frames/1/utc", serde_json::json!(1783011600)),
            ("/frames/1/values/low", serde_json::json!(1.01)),
            ("/frames/0/values", serde_json::json!({})),
            ("/overrides/0/time", serde_json::json!(-1)),
            ("/overrides/0/values", serde_json::json!({"speed":2})),
            ("/overrides/0/values", serde_json::json!({"visibility":0})),
        ] {
            let mut invalid = file.clone();
            *invalid.pointer_mut(pointer).unwrap() = value;
            assert!(
                serde_json::from_value::<Forecast>(invalid).is_err(),
                "{pointer}"
            );
        }
    }

    #[test]
    fn replay_clock_is_overridable_and_does_not_replace_saved_sky() {
        let mut settings = Preferences::default();
        settings.select(Id::Sky, "night");
        settings.use_forecast_clock();
        assert_eq!(settings.value(Id::Sky), "clock");
        let restored: Preferences = toml::from_str(&toml::to_string(&settings).unwrap()).unwrap();
        assert_eq!(restored.value(Id::Sky), "night");
        settings.select(Id::Sky, "day");
        assert_eq!(settings.value(Id::Sky), "day");
    }
}
