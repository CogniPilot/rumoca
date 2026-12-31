use super::*;
use crate::forecast::Forecast;

/// The season menu's position of a persisted choice.
pub(super) fn season_choice(value: &str) -> usize {
    crate::actions::Id::Season.widget().choice_index(value)
}

#[test]
fn surveyed_tree_bend_uses_enu_wind_and_a_local_phase() {
    let range = |height| tree_range([5., height, 4.], [5., 200., 4.]);
    assert_eq!(range(201.), (1., 1.));
    assert_eq!(range(240.), (1., 0.5));
    let fade = tree_fade();
    assert_eq!(range(200. + fade.start), (1., 0.));
    assert_eq!(range(200. + fade.start.midpoint(fade.end)), (0.5, 0.));
    assert_eq!(range(200. + fade.end), (0., 0.));
    let bend = |t, wind| tree_bend(t, wind, [-310., 140.]);
    assert_eq!(bend(2., [0., 0.]), [0., 0.]);
    let east = bend(2., [5., 0.]);
    let north = bend(2., [0., 5.]);
    assert!(east[0] > 0. && north[1] < 0.);
    assert_eq!(east[0], -north[1]);
    assert!(bend(2., [20., 0.])[0] > east[0]);
    assert_ne!(east, bend(3., [5., 0.]));
    assert_ne!(east, tree_bend(2., [5., 0.], [-300., 140.]));
}

#[test]
fn reflection_key_tracks_light_and_weather_at_the_capture_resolution() {
    let key = |east, low, middle, storm| {
        reflection_key([east, 0.125, -0.125], [low, middle, 0.25, storm], 12000.)
    };
    let capture = key(-0.25, 0.4, 0.5, 0.1);
    assert_eq!(capture, [-25., 13., -13., 40., 0.5, 0.25, 10., 12000.]);
    assert_eq!(capture, key(-0.254, 0.404, 0.5, 0.104));
    assert_ne!(capture, key(-0.256, 0.4, 0.5, 0.1));
    assert_ne!(capture, key(-0.25, 0.4, 0.501, 0.1));
}

#[test]
fn reflection_capture_expires_on_weather_changes_rewind_and_storm_flashes() {
    assert_eq!(reflection_capture(0., None, 0., true), [0., 256., 96.]);
    let reuse = |now, storm, same| reflection_capture(now, Some(0.), storm, same)[0] > 0.;
    assert!(reuse(0.349, 0., true));
    assert!(!reuse(0.35, 0., true));
    assert!(reuse(0.074, 0.8, true));
    assert!(!reuse(0.075, 0.8, true));
    assert!(!reuse(-0.01, 0., true));
    assert!(!reuse(0., 0., false));
}

fn sample() -> Weather {
    Weather::at_site(
        1798333200.,
        0.,
        [40.412875, -86.939363],
        [3., 4.],
        0.45,
        24000.,
    )
    .unwrap()
}

#[test]
fn site_clock_and_defaults_match_the_browser_forecast() {
    let site = Weather::at_site(100., 3.25, [45., -85.], [-2., 3.], 0.25, 0.).unwrap();
    assert_eq!(site.utc, 103.25);
    assert_eq!([site.east, site.north], [-2., 3.]);
    assert_eq!(site.layers, [0.25, 0., 0.]);
    assert_eq!(site.visibility, 24000.);
    assert_eq!([site.rain, site.snow, site.hail], [0.; 3]);
    let fog = Weather::at_site(100., 1., [0.; 2], [0.; 2], 0.75, 350.).unwrap();
    assert_eq!(fog.visibility, 350.);
}

#[test]
fn automatic_snow_uses_local_temperature_and_world_height() {
    let utc = 1798588800.;
    let origin = [37.62, -122.38];
    let clear = |datum| Weather::at_elevation(utc, 0., origin, [0.; 2], 0., 0., datum).unwrap();
    let auto = season_choice("auto");
    let coast = landscape_season(&clear(0.), 0., 0., auto)[3];
    let alpine = landscape_season(&clear(3000.), 3000., 0., auto)[3];
    assert!((2300. ..2310.).contains(&coast));
    assert!((coast - alpine - 3000.).abs() < 0.001);
    assert!(landscape_season(&clear(0.), 0., 1800., season_choice("winter"))[3] < 0.);
    let pinned: Forecast = serde_json::from_value(serde_json::json!({
        "version":1, "frames":[{"utc":utc,"values":{"kelvin":286.15,
            "east":0,"north":0,"rain":0,"snow":0,"low":0,"middle":0,"high":0}}],
        "overrides":[{"time":4,"values":{"kelvin":268.15}},{"time":8,"clear":true,"values":{}}]
    }))
    .unwrap();
    let line = |time| {
        let weather = pinned.at(time, origin, |_| {}).unwrap();
        landscape_season(&weather, 300., 0., auto)[3]
    };
    assert_eq!(line(0.), 2000.);
    assert!(line(4.) < 0.);
    assert_eq!(line(8.), line(0.));
}

#[test]
fn weather_inputs_affect_visibility_and_accumulation() {
    let mut input = sample();
    let dry = input.observe(None).unwrap();
    assert_eq!(dry.speed, 5.);
    assert!((dry.cover - 0.45).abs() < 1e-8);
    assert!((dry.range - 24000.).abs() < 1e-6);
    input.layers[1] = 0.5;
    input.visibility = 400.;
    input.hail = 5.;
    input.snow = 5.;
    let wet = input.observe(None).unwrap();
    assert!((wet.cover - 0.725).abs() < 1e-8);
    assert_eq!(wet.snow_mix, 0.5);
    assert!(wet.range < 400. && wet.range > 100.);
    assert!(wet.storm && wet.precipitation > 0.);
}

#[test]
fn earth_turns_beneath_a_fixed_catalog() {
    let mut input = sample();
    input.utc = 946728000.;
    input.latitude = 0.;
    input.longitude = 0.;
    assert_eq!(tai_minus_utc(input.utc), 32.);
    let LocalSky {
        rotation: r, tdb, ..
    } = input.frame([0., 0.]).unwrap();
    assert!((tdb - 64.184).abs() < 0.001);
    let longitude = (r[2][1].atan2(r[2][0])).to_degrees().rem_euclid(360.);
    assert!((longitude - 280.46062).abs() < 0.0001);
    input.utc += 86164.09;
    let next = input.frame([0., 0.]).unwrap().rotation;
    for (axis, aligned) in r.as_flattened().iter().zip(next.as_flattened()) {
        assert!((axis - aligned).abs() < 1e-5);
    }
}

#[test]
fn de440s_lafayette_directions_and_epoch_limits() {
    let dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../modelica/packs/RumPakStd/Resources/Astronomy");
    let kernel = Ephemeris::from_de440s(std::fs::read(dir.join("de440s.bsp")).unwrap()).unwrap();
    let mut input = sample();
    // An independent cosine-series evaluation at 2026-12-27 01:00 UTC.
    let expected = [
        -0.4711292, -0.1609471, -0.5236048, -0.8356381, -0.4346665, -0.2805215, 0.7457964,
        0.7980472, 0.7014655,
    ];
    let observation = input.observe(Some(&kernel)).unwrap();
    for ([e, n, u, brightness], expected_up) in observation.bodies.into_iter().zip(expected) {
        assert!((e * e + n * n + u * u - 1.).abs() < 1e-9);
        assert!((u - expected_up).abs() < 1e-6, "{u} vs {expected_up}");
        assert!(brightness > 0.);
    }
    input.utc = 10_000_000_000.;
    assert_eq!(input.observe(Some(&kernel)).unwrap().bodies[2], [0.; 4]);
    assert!(Ephemeris::from_de440s(vec![0; 1024]).is_none());
}

#[test]
fn ship_motion_changes_the_local_horizon() {
    let mut input = sample();
    input.latitude = 0.;
    input.longitude = 0.;
    let anchor = input.frame([0., 0.]).unwrap();
    let east = input.frame([111_319.490_793, 0.]).unwrap();
    let north = input.frame([0., 111_319.490_793]).unwrap();
    assert!((east.longitude - 1.).abs() < 1e-6);
    assert!((north.latitude - 1.).abs() < 1e-6);
    assert_eq!(anchor.tdb, east.tdb);
    let dot: f64 = anchor.rotation[2]
        .iter()
        .zip(east.rotation[2])
        .map(|(a, b)| a * b)
        .sum();
    assert!((dot - 1f64.to_radians().cos()).abs() < 1e-7);
}
