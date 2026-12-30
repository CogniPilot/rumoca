use super::*;
use crate::deck::{Deck, Image, Page, Surface, chart_distance, panel};
use std::f32::consts::FRAC_PI_2;

fn near(a: f32, b: f32) {
    assert!((a - b).abs() < 0.0001, "{a} vs {b}");
}

#[test]
fn north_wrap_and_reference_clipping() {
    let d = &panel::COMPASS;
    let heading = |heading, reference| {
        HeadingStrip::Input {
            heading,
            reference,
            step: d.step,
            spacing: d.spacing,
            center: d.x,
            count: d.count as f32,
            margin: d.margin,
        }
        .project()
    };
    assert_eq!(heading(359.5, 0.).current, 0.);
    assert_eq!(heading(-1., 0.).current, 359.);
    assert_eq!(heading(359., 1.).referenceX, d.x + 2. * d.spacing);
    assert_eq!(heading(1., 359.).referenceX, d.x - 2. * d.spacing);
    assert_eq!(heading(0., 80.).referenceX, d.x + 16. * d.spacing);
    assert_eq!(heading(0., 240.).referenceX, d.x - 16. * d.spacing);
}

#[test]
fn tape_preserves_window_and_signed_height() {
    let tick = |index, unsigned| {
        VerticalMark::Input {
            value: 1.,
            step: 10.,
            spacing: 30.,
            index,
            center: 360.,
            unsigned,
            height: 50.,
            inset: 1.,
            clearance: 11.,
        }
        .project()
    };
    assert_eq!(tick(0., 0.).visible, 0.);
    assert_eq!(tick(1., 1.).visible, 0.);
    assert_eq!(tick(1., 0.).visible, 1.);
    assert_eq!(tick(1., 0.).label, 0.);
    let below = tick(2., 0.);
    assert_eq!(below.mark, -20.);
    assert_eq!((below.visible, below.label), (1., 1.));
}

#[test]
fn bank_rotation_respects_aspect_and_pitch_sign() {
    let plane = Horizon {
        origin: [240., 120.],
        bank: FRAC_PI_2,
        aspect: 2.,
    };
    near(plane.point(10., 0.)[1], 100.);
    near(plane.point(0., 10.)[0], 245.);
    let rung = |pitch| {
        PitchMark::Input {
            pitch,
            step: 5.,
            index: 0.,
            height: 720.,
            horizon: 0.5,
            spacing: 0.05,
            extent: 216.,
            span: 134.,
            gap: 48.,
            hook: 14.,
            dashes: 4.,
            extra: 10.,
            duty: 7. / 12.,
        }
        .project()
    };
    assert_eq!(rung(0.).outerX, 216.);
    let lower = rung(-2.5);
    assert_eq!((lower.broken, lower.label), (1., 5.));
    near(lower.y, 36.);
    near(lower.hookY, 22.);
    near(lower.dash, 14.);
    let upper = rung(2.5);
    near(upper.y, -36.);
    near(upper.hookY, -22.);
    assert_eq!(upper.broken, 0.);
}

#[test]
fn approach_flags_and_game_status_are_independent() {
    for (localizer, glide) in [(0., 0.), (0., 1.), (1., 0.), (1., 1.)] {
        let bars = ApproachBars::Input {
            x: 256.,
            y: 256.,
            span: 118.,
            lateral: 0.5,
            vertical: 0.25,
            horizontal: 96.,
            downward: 96.,
            localizer,
            glide,
        }
        .project();
        assert_eq!((bars.showLoc, bars.showGs), (localizer, glide));
        assert_eq!(bars.active, localizer.max(glide));
        assert_eq!((bars.barX, bars.barY), (304., 232.));
    }
    let state = |count, lock, incoming| {
        StoreStatus::Input {
            count,
            lock,
            incoming,
            tracked: 1.,
        }
        .project()
    };
    assert_eq!(state(0., 1., 0.).status, 0.);
    assert_eq!(state(1., 0.6, 0.).status, 2.);
    assert_eq!(state(1., 1., 0.).status, 3.);
    assert_eq!(state(1., 1., 1.).threat, 2.);
}

#[test]
fn track_up_keeps_the_map_and_edge_markers_registered() {
    let mut screen = Deck::default().screens[1];
    let d = chart_distance([3000., 4000.]);
    assert_eq!(d, 5000.);
    let north = screen.chart_view(d, &|_| 90.);
    assert_eq!(north.radius, 5. * 1852.);
    assert_eq!(north.rotation, 0.);
    screen.track_up = true;
    let track = screen.chart_view(d, &|_| 90.);
    near(track.rotation, FRAC_PI_2);
    let point = |east| {
        ChartContact::Input {
            east,
            north: 0.,
            heading: 90.,
            radius: track.radius,
            rotation: track.rotation,
            x: 256.,
            y: 256.,
            pixels: 256.,
            clipX: 189.,
            clipY: 173.,
            trail: 25.,
        }
        .project()
    };
    let near_point = point(track.radius / 2.);
    near(near_point.px, 256.);
    near(near_point.py, 128.);
    near(near_point.tailY, 153.);
    assert_eq!(near_point.clipped, 0.);
    let offscreen = point(2. * track.radius);
    near(offscreen.py, 83.);
    near(offscreen.angle, 0.);
    assert_eq!(offscreen.clipped, 1.);
}

#[test]
fn console_caps_move_across_fixed_legends_and_bezel_labels_follow_the_key() {
    use crate::deck::{Face, cassette_key_axis};

    for slot in [64, 93] {
        assert_eq!(Face::Cap(slot).travel(0.125), [0., 0., -0.125]);
        assert_eq!(Face::Legend(slot).travel(0.125), [0., 0., -0.125]);
    }
    for slot in [65, 92] {
        assert_eq!(Face::Cap(slot).travel(0.125), [0., -0.125, 0.]);
        assert_eq!(Face::Legend(slot).travel(0.125), [0.; 3]);
    }
    assert_eq!(cassette_key_axis(), [0., -1., 0.]);
    let lamp = panel::COCKPIT;
    assert_eq!(
        [lamp.tapeRed, lamp.tapeGreen, lamp.tapeBlue],
        [1., 0.17, 0.003]
    );
}

#[test]
fn exact_console_uv_boundaries_pick_the_drawn_knobs() {
    for (surface, first) in [(Surface::ConsoleLeft, 65), (Surface::ConsoleRight, 69)] {
        for (uv, offset) in [(0., 0), (0.249, 0), (0.25, 1), (0.5, 2), (0.75, 3), (1., 3)] {
            assert_eq!(surface.console_key(uv), Some(first + offset));
        }
        assert_eq!(surface.console_key(f32::NAN), None);
    }
    assert_eq!(Surface::Hud.console_key(0.3), None);
}

#[test]
fn panel_test_and_power_suppress_the_backdrop_and_its_labels() {
    let mut deck = Deck::default();
    let left = |deck: &Deck| deck.layer(Surface::Left, true, true);
    let right = |deck: &Deck| deck.layer(Surface::Right, true, true);
    assert!(left(&deck).video);
    assert!(right(&deck).chart);
    deck.screens[0].simple = true;
    assert!(!left(&deck).labels);
    deck.screens[0].page = Page::Stores;
    assert!(left(&deck).labels);
    deck.screens[0].page = Page::Camera;
    deck.screens[0].test = true;
    let test = left(&deck);
    assert!(test.pattern && test.labels && !test.live && !test.video);
    assert!(right(&deck).chart);
    deck.test = true;
    assert!(right(&deck).pattern && !right(&deck).chart);
    deck.screens[0].powered = false;
    let blank = left(&deck);
    assert!(!blank.pattern && !blank.live && !blank.labels && !blank.video);
}

#[test]
fn hud_updates_do_not_consume_deferred_console_changes() {
    let mut cache = crate::deck::DisplayCache::default();
    let mut deck = Deck::default();
    let mut paint = |deck: &Deck, master: f32, all, changed| {
        let read = |name: &str| {
            if name == "exteriorLightCommand" {
                master
            } else {
                0.
            }
        };
        cache.compose(deck, &read, all, changed).map(|s| s.paint)
    };
    assert_eq!(paint(&deck, 0., true, false), [true; 6]);
    let quiet = [true, true, true, true, false, false];
    assert_eq!(paint(&deck, 0., true, false), quiet);
    assert_eq!(
        paint(&deck, 1., false, false),
        [true, false, false, false, false, false]
    );
    assert_eq!(
        paint(&deck, 1., true, false),
        [true, true, true, true, true, false]
    );
    assert_eq!(paint(&deck, 1., true, false), quiet);
    deck.dimmer = 0.;
    deck.flood = 0.75;
    assert_eq!(paint(&deck, 1., true, false), [true; 6]);
    near(deck.brightness(Surface::Data), 0.25);
    near(deck.brightness(Surface::ConsoleRight), 0.23 + 0.75 * 0.25);
    assert_eq!(paint(&deck, 1., true, false), quiet);
    assert_eq!(paint(&deck, 1., true, true), [true; 6]);
}

#[test]
fn every_instrument_page_emits_software_and_gpu_draws() {
    let mut deck = Deck::default();
    let read = |name: &str| match name {
        "hudHeading" => 359.7,
        "hudPitch" => -5.,
        "hudBank" => 0.4,
        "hudHorizon" | "hudFlightPathX" | "hudFlightPathY" => 0.5,
        "hudLadderSpacing" => 0.05,
        "airspeed" => 180.,
        "altitudeMSL" => 4000.,
        "localizerVisible" | "match.armed" => 1.,
        "match.rack" => 11.,
        _ => 0.,
    };
    deck.update(&read);
    let pages = [
        Page::Flight,
        Page::Map,
        Page::Camera,
        Page::Guidance,
        Page::Stores,
        Page::Fuel,
        Page::Systems,
    ];
    let screens = pages.map(|page| (Surface::Left, page));
    let fixed = [
        Surface::Hud,
        Surface::Data,
        Surface::ConsoleLeft,
        Surface::ConsoleRight,
    ]
    .map(|surface| (surface, Page::Flight));
    for (surface, page) in screens.into_iter().chain(fixed) {
        deck.screens[0].page = page;
        let mut pixels = Image::new(surface.size());
        let mut list = Image::display_list(surface.size());
        deck.render(surface, &mut pixels, &read, 4200.);
        deck.render(surface, &mut list, &read, 4200.);
        assert!(pixels.rgba.chunks_exact(4).any(|p| p[1] > 100));
        assert!(list.display_bytes().1 > 0);
    }
}
