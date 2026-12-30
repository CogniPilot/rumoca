use super::*;

fn pair() -> [Aircraft; 2] {
    let a = Aircraft {
        position: [0., 0., 700.],
        height: 700.,
        carried: std::array::from_fn(|i| [(i + 2) as f64, 0., 0., 700., 1., 0., 0., 0.]),
        ..Default::default()
    };
    [
        a,
        Aircraft {
            position: [0., 1800., 700.],
            heading: std::f64::consts::PI,
            carried: std::array::from_fn(|i| [(i + 2) as f64, 0., 1800., 700., 0., 0., 0., 1.]),
            ..a
        },
    ]
}
#[test]
fn manual_release_without_lock_keeps_flying_straight() {
    for teams in [[1, 2], [1, 1]] {
        let mut arena = Arena::new(&teams, true).unwrap();
        let mut flight = pair();
        flight[0].manual = true;
        flight[0].missile = true;
        flight[1].position[0] = 4_000.;
        for _ in 0..22 {
            arena.advance(0.04, &flight).unwrap();
        }
        assert_eq!(arena.pilots[0].lock, 0.);
        assert_eq!(arena.pilots[0].missiles, 5);
        assert_eq!(arena.shots.len(), 1);
        let shot = &arena.shots[0];
        assert!(shot.missile && shot.target.is_none());
        assert!(shot.position[1] > shot.origin[1]);
        assert_eq!(shot.position[0], shot.origin[0]);
        assert!(!arena.pilots[1].defense.incoming);
    }
}

#[test]
fn finish_keeps_time_and_patrol_but_does_not_score_again() {
    let mut game = Arena::new(&[1, 2], true).unwrap();
    let mut aircraft = pair();
    aircraft[0].crashed = true;
    aircraft[1].manual = true;
    aircraft[1].cannon = true;
    game.advance(0.04, &aircraft).unwrap();
    let rounds = game.pilots[1].rounds;
    assert_eq!(game.winner(), Some(2));
    for _ in 0..160 {
        game.advance(0.04, &aircraft).unwrap();
    }
    assert!(game.elapsed > 6.);
    assert!(game.events.is_empty());
    assert!(game.shots.is_empty());
    assert_eq!(game.pilots[1].phase, "Orbit");
    assert_eq!(game.pilots[1].rounds, rounds);
    assert_eq!(game.winner(), Some(2));
}
#[test]
fn simultaneous_elimination_is_a_draw() {
    let mut game = Arena::new(&[1, 2], true).unwrap();
    for p in &mut game.pilots {
        p.defense = Default::default();
    }
    for _ in 0..640 {
        game.advance(0.04, &pair()).unwrap();
    }
    assert_eq!(game.winner(), Some(0));
    assert!(game.pilots.iter().all(|p| p.health == 0 && p.missiles == 4));
}
#[test]
fn no_automatic_weapons_on_manual_aircraft_or_when_disabled() {
    for armed in [true, false] {
        let mut game = Arena::new(&[1, 2], armed).unwrap();
        let mut flight = pair();
        for p in &mut flight {
            p.manual = armed;
        }
        for _ in 0..200 {
            game.advance(0.04, &flight).unwrap();
        }
        assert_eq!(game.serial, 0);
        assert_eq!(game.pilots[0].lock, if armed { 1. } else { 0. });
    }
}
#[test]
fn press_releases_one_missile_and_tracers_are_rounds() {
    let mut game = Arena::new(&[1, 2], true).unwrap();
    let mut flight = pair();
    flight[0].manual = true;
    flight[1].manual = true;
    for _ in 0..32 {
        game.advance(0.04, &flight).unwrap();
    }
    flight[0].cannon = true;
    flight[0].missile = true;
    for _ in 0..24 {
        game.advance(0.04, &flight).unwrap();
    }
    assert_eq!(game.shots.iter().filter(|s| s.missile).count(), 1);
    assert_eq!(game.shots.iter().filter(|s| s.tracer).count(), 23);
    assert!(
        game.shots
            .iter()
            .all(|s| s.owner == 0 && (!s.missile || s.target == Some(1)))
    );
}
#[test]
fn validation_and_patrol() {
    assert!(Arena::new(&[], false).is_err());
    assert!(Arena::new(&[1, 3], true).is_err());
    let mut game = Arena::new(&[1, 1], true).unwrap();
    assert!(game.advance(0.04, &[]).is_err());
    assert!(game.advance(f64::NAN, &pair()).is_err());
    game.advance(0.04, &pair()).unwrap();
    assert!(
        game.pilots
            .iter()
            .all(|p| p.phase == "Orbit" && p.target.is_none())
    );
    assert_eq!(game.winner(), None);
}

#[test]
fn manual_runway_start_exposes_the_contact_and_cannon_without_starting_the_chase() {
    for armed in [false, true] {
        let mut game = Arena::new(&[1, 2], armed).unwrap();
        let mut flight = pair();
        flight[0].height = 2.;
        flight[0].manual = true;
        flight[0].cannon = true;
        flight[0].missile = true;
        let rounds = game.pilots[0].rounds;
        let rack = game.pilots[0].rack;
        for _ in 0..5 {
            game.advance(0.04, &flight).unwrap();
        }
        let player = &game.pilots[0];
        assert_eq!(player.rounds < rounds, armed);
        assert_eq!(player.target, Some(1));
        assert_eq!(player.lock, 0.);
        assert_eq!(player.rack, rack);
        assert_eq!(game.pilots[1].target, None);
        assert_eq!(game.pilots[1].phase, "Orbit");
    }
}

#[test]
fn ground_start_holds_the_rest_of_the_formation_until_departure() {
    let mut game = Arena::new(&[1, 2], true).unwrap();
    let mut flight = pair();
    flight[0].height = 2.;
    for _ in 0..200 {
        game.advance(0.04, &flight).unwrap();
    }
    assert_eq!(game.serial, 0);
    assert_eq!(game.pilots[0].phase, "Departing");
    assert_eq!(game.pilots[1].phase, "Orbit");
    flight[0].height = 110.;
    game.advance(0.04, &flight).unwrap();
    assert_eq!(game.pilots[1].target, Some(0));
    flight[0].height = 85.;
    game.advance(0.04, &flight).unwrap();
    assert_eq!(game.pilots[1].target, Some(0));
}

#[test]
fn mounted_stores_follow_the_aircraft_when_banked() {
    let mut game = Arena::new(&[1, 2], true).unwrap();
    let mut flight = pair();
    flight[0].bank = std::f64::consts::FRAC_PI_2;
    flight[0].manual = true;
    flight[0].cannon = true;
    game.advance(0.04, &flight).unwrap();
    let [_, left, up] = game.mounts()[0];
    let [east, _, height] = game.pieces()[0].position;
    assert!((east - up).abs() < 1e-9);
    assert!((height - 700. - left).abs() < 1e-9);
    assert!(Arena::new(&[1], false).unwrap().mounts().is_empty());
}

#[test]
fn round_clock_retains_phase_at_different_frame_rates() {
    for (dt, n) in [(0.04, 25), (0.01, 100), (0.025, 40), (0.1, 10)] {
        let mut game = Arena::new(&[1], true).unwrap();
        assert_eq!(game.pilots[0].rounds, 500);
        assert_eq!(game.pilots[0].missiles, 6);
        let mut plane = pair()[0];
        plane.manual = true;
        plane.cannon = true;
        for _ in 0..n {
            game.advance(dt, &[plane]).unwrap();
        }
        let remaining = game.pilots[0].rounds;
        for _ in 0..n {
            game.advance(dt, &[plane]).unwrap();
        }
        assert_eq!(remaining - game.pilots[0].rounds, 100);
        assert!(game.pieces().iter().any(|p| p.tracer));
    }
}

#[test]
fn mounted_entity_keeps_identity_and_uses_committed_world_pose() {
    let mut f = pair();
    f[0].manual = true;
    f[1].manual = true;
    let mut game = Arena::new(&[1, 2], true).unwrap();
    for _ in 0..31 {
        game.advance(0.04, &f).unwrap();
    }
    f[0].carried[1] = [3., 4., 1., 702., 1., 0., 0., 0.];
    f[0].missile = true;
    game.advance(0.04, &f).unwrap();
    let s = &game.shots[0];
    assert_eq!((s.entity, s.owner), (3, 0));
    assert!(s.position[0] > 3.9 && s.position[2] > 701.9);
    assert_eq!(game.pilots[0].rack, 0b111101);
    assert!(s.glow > 0.);
}

#[test]
fn flame_and_smoke_fade_in_sequence_during_an_unlocked_flyby() {
    let mut f = pair();
    f[0].manual = true;
    f[1].manual = true;
    f[1].position[0] = 4_000.;
    let mut game = Arena::new(&[1, 2], true).unwrap();
    f[0].missile = true;
    game.advance(0.04, &f).unwrap();
    for _ in 0..64 {
        game.advance(0.04, &f).unwrap();
    }
    assert!(game.shots[0].glow > 0.);
    for _ in 0..102 {
        game.advance(0.04, &f).unwrap();
    }
    assert_eq!(game.shots[0].glow, 0.);
    assert!(game.shots[0].smoke > 0.);
    for _ in 0..28 {
        game.advance(0.04, &f).unwrap();
    }
    assert_eq!(game.shots[0].smoke, 0.);
    for _ in 0..315 {
        game.advance(0.04, &f).unwrap();
    }
    assert!(game.shots.is_empty());
}

#[test]
fn cues_follow_the_receiving_actor_and_clear_on_loss() {
    let mut f = pair();
    f[0].manual = true;
    f[1].manual = true;
    let mut game = Arena::new(&[1, 2], true).unwrap();
    game.advance(0.04, &f).unwrap();
    assert_eq!(game.pilots[0].tone, 1);
    for _ in 0..30 {
        game.advance(0.04, &f).unwrap();
    }
    assert_eq!(game.pilots[0].tone, 2);
    game.serial = 2; // Select the deterministic diversion case.
    f[0].missile = true;
    for _ in 0..2 {
        game.advance(0.04, &f).unwrap();
    }
    assert_eq!(game.pilots[1].tone, 3);
    assert_eq!(game.pilots[0].tone, 2);
    f[1].flare = true;
    for _ in 0..2 {
        game.advance(0.04, &f).unwrap();
    }
    assert_eq!(game.pilots[1].tone, 2);
    f[0].heading = std::f64::consts::PI;
    game.advance(0.04, &f).unwrap();
    assert_eq!(game.pilots[0].tone, 0);
}

#[test]
fn game_cue_requires_a_sustained_central_contact_and_resets_immediately() {
    let mut f = pair();
    for plane in &mut f {
        plane.manual = true;
    }
    let mut game = Arena::new(&[1, 2], true).unwrap();
    for contact in [
        [0., 3200., 700.],
        [390., 1800., 700.],
        [0., 220., 700.],
        [0., 2500., 1150.],
    ] {
        f[1].position = contact;
        for _ in 0..32 {
            game.advance(0.04, &f).unwrap();
            assert_eq!((game.pilots[0].lock, game.pilots[0].tone), (0., 0));
        }
        f[1].position = [0., 1800., 700.];
        game.advance(0.04, &f).unwrap();
        assert_eq!(game.pilots[0].tone, 1);
        for _ in 0..30 {
            game.advance(0.04, &f).unwrap();
        }
        assert_eq!(game.pilots[0].tone, 2);
    }
}

#[test]
fn stationary_marker_loss_is_latched_and_keeps_the_world_path() {
    let mut f = pair();
    f[0].manual = true;
    f[1].manual = true;
    let mut game = Arena::new(&[1, 2], true).unwrap();
    for _ in 0..31 {
        game.advance(0.04, &f).unwrap();
    }
    f[0].missile = true;
    game.advance(0.04, &f).unwrap();
    assert_eq!(game.shots[0].origin, game.shots[0].position);
    f[1].position = [-1800., 0., 700.];
    game.advance(0.04, &f).unwrap();
    assert!(game.shots[0].target.is_none());
    f[1].position = [0., 1800., 700.];
    game.advance(0.04, &f).unwrap();
    assert!(game.shots[0].target.is_none());
    assert!(game.shots[0].position[1] > 0.);
}

#[test]
fn a_diversion_bursts_at_the_moving_ember_and_leaves_the_aircraft_intact() {
    let mut f = pair();
    let mut game = Arena::new(&[1, 2], true).unwrap();
    f[0].manual = true;
    f[1].manual = true;
    game.serial = 2;
    for _ in 0..32 {
        game.advance(0.04, &f).unwrap();
    }
    f[0].missile = true;
    game.advance(0.04, &f).unwrap();
    let mut last = None;
    for i in 0..140 {
        f[1].position[0] += 3.;
        f[1].flare = i == 15;
        game.advance(0.04, &f).unwrap();
        if let Some(p) = game.events.iter().find_map(|e| e.ember) {
            last = Some(p);
        }
        if let Some(burst) = game.events.iter().find(|e| e.kind == "burst") {
            let delta = offset(burst.position, last.expect("visible light"));
            assert!(dot(delta, delta) < 9.);
            assert!(burst.position[0] > 60.);
            assert!(game.shots.is_empty());
            assert_eq!(game.pilots[1].health, 100);
            return;
        }
    }
    panic!("No flare burst");
}

#[test]
fn npc_uses_one_decoy_per_danger() {
    let mut f = pair();
    f[0].manual = true;
    f[1].manual = true;
    let mut game = Arena::new(&[1, 2], true).unwrap();
    for _ in 0..32 {
        game.advance(0.04, &f).unwrap();
    }
    f[1].manual = false;
    game.serial = 2;
    f[0].missile = true;
    for _ in 0..26 {
        game.advance(0.04, &f).unwrap();
    }
    assert_eq!(game.pilots[1].defense.flares, 3);
    assert_eq!(game.pilots[1].defense.chaff, 3);
    assert!(game.shots[0].decoy.is_some());
    assert!(game.shots[0].target.is_none());
    for _ in 0..80 {
        game.advance(0.04, &f).unwrap();
    }
    assert_eq!(game.pilots[1].health, 100);
    assert_eq!(game.pilots[1].defense.chaff, 2);
    assert_eq!(game.pilots[1].defense.flares, 3);
    assert_eq!(game.pilots[0].lock, 0.);
}

#[test]
fn manual_releases_have_independent_buttons_and_finite_stores() {
    let mut plane = pair()[0];
    plane.manual = true;
    let mut game = Arena::new(&[1], true).unwrap();
    for n in 0..5 {
        plane.chaff = true;
        plane.flare = true;
        game.advance(0.04, &[plane]).unwrap();
        let defense = &game.pilots[0].defense;
        assert_eq!(defense.chaff, 2_u8.saturating_sub(n));
        assert_eq!(defense.flares, 3_u8.saturating_sub(n));
        assert_eq!(game.events.iter().any(|e| e.kind == "chaff"), n < 3);
        assert_eq!(game.events.iter().any(|e| e.kind == "flares"), n < 4);
        plane.chaff = false;
        plane.flare = false;
        for _ in 0..125 {
            game.advance(0.04, &[plane]).unwrap();
        }
    }
}

#[test]
fn held_manual_decoy_needs_a_new_press() {
    let mut f = pair()[0];
    f.manual = true;
    f.chaff = true;
    let mut game = Arena::new(&[1], true).unwrap();
    for _ in 0..125 {
        game.advance(0.04, &[f]).unwrap();
    }
    assert_eq!(game.pilots[0].defense.chaff, 2);
    f.chaff = false;
    game.advance(0.04, &[f]).unwrap();
    f.chaff = true;
    game.advance(0.04, &[f]).unwrap();
    assert_eq!(game.pilots[0].defense.chaff, 1);
    let mut disabled = Arena::new(&[1], false).unwrap();
    disabled.advance(0.04, &[f]).unwrap();
    assert!(disabled.events.is_empty());
}

#[test]
fn paint_follows_the_relative_path_even_on_a_banked_airframe() {
    let plane = Aircraft {
        bank: -0.86,
        pitch: 0.12,
        heading: 1.73,
        ..pair()[0]
    };
    let body = [[-2., 2., 3.], [-2., 2., -1.]];
    let relative = |point| offset(plane.attachment(point), plane.position);
    let hit = |id| {
        damage::Mark::project(
            plane,
            relative([-2., 2., 0.]),
            body.map(relative),
            id,
            false,
        )
        .unwrap()
    };
    let first = hit(11);
    assert_eq!(first.location, hit(98).location);
    for (actual, expected) in first.path.unwrap().into_iter().zip(body) {
        let error = offset(actual, expected);
        assert!(dot(error, error) < 1e-18);
    }
    let error = offset(first.location, [-2., 2., 0.]);
    assert!(dot(error, error) < 1e-18);
}

#[test]
fn a_hit_marks_one_side_and_a_severe_wing_hit_detaches_it() {
    let plane = pair()[0];
    let left = plane.attachment([0., 0.84, 0.]);
    let port = damage::Mark::project(
        plane,
        [0.; 3],
        [offset(left, plane.position), [0.; 3]],
        9,
        false,
    )
    .unwrap();
    assert_eq!(port.normal, [0., 1., 0.]);
    assert_eq!(port.part, 6);
    let wing =
        damage::Mark::project(plane, [-2., 0., -1.], [[-2., 0., -2.], [0.; 3]], 5, true).unwrap();
    assert!(wing.path.is_none());
    assert_eq!(wing.normal, [0., 0., -1.]);
    let mut game = Arena::new(&[1, 2], true).unwrap();
    game.apply_hit(
        damage::Hit {
            plane: 0,
            mark: wing,
            points: 36,
            rocket: true,
        },
        plane,
        0.04,
    );
    assert_eq!(game.pilots[0].components[wing.part], 0);
    assert_eq!(game.events[1].kind, "detach");
}

#[test]
fn broken_wing_removes_only_its_stores_and_tank_explodes_once() {
    let mut game = Arena::new(&[1, 2], true).unwrap();
    let mark = |part| damage::Hit {
        plane: 0,
        mark: damage::Mark {
            part,
            location: [0.; 3],
            path: None,
            size: 0.1,
            normal: [0., 0., 1.],
            rotation: 0.,
            loss: if part == 6 { 52 } else { 100 },
        },
        rocket: true,
        points: 2,
    };
    for i in [0, 0, 0, 6, 6, 6] {
        game.apply_hit(mark(i), pair()[0], 0.04);
    }
    assert_eq!(game.pilots[0].components, [0, 100, 100, 100, 100, 100, 0]);
    assert_eq!(game.pilots[0].missiles, 3);
    assert_eq!(game.pilots[0].rack, 0b101010);
    assert_eq!(game.pilots[0].health, 0);
    assert_eq!(game.events.iter().filter(|e| e.kind == "fuel").count(), 1);
    assert_eq!(game.events.iter().filter(|e| e.kind == "detach").count(), 1);
}

#[test]
fn only_sustained_disabled_descent_eliminates_a_flying_pilot() {
    let mut game = Arena::new(&[1, 2], true).unwrap();
    let mut aircraft = pair();
    for jet in &mut aircraft {
        jet.manual = true;
    }
    let step = |game: &mut Arena, aircraft: &mut [Aircraft; 2], dx: f64| {
        for plane in aircraft.iter_mut() {
            plane.position[0] += dx;
            plane.position[2] -= 0.35;
            plane.height -= 0.35;
        }
        game.advance(0.04, aircraft).unwrap();
    };
    game.pilots[0].components[0] = 26;
    for _ in 0..32 {
        step(&mut game, &mut aircraft, 1.);
    }
    step(&mut game, &mut aircraft, 3.);
    for _ in 0..32 {
        step(&mut game, &mut aircraft, 1.);
    }
    assert_eq!(game.winner(), None);
    for _ in 0..10 {
        step(&mut game, &mut aircraft, 1.);
    }
    assert_eq!(game.winner(), Some(2));
    assert_eq!(game.pilots[1].health, 100);
    assert_eq!(game.events.iter().filter(|e| e.kind == "out").count(), 1);
}

#[test]
fn only_the_loss_shot_slows_playback_while_following_survivors() {
    let mut camera = crate::traffic::formation::Director::default();
    let mut arena = Arena::new(&[1, 1, 2], true).unwrap();
    arena.pilots[0].health = 0;
    arena.pilots[1].health = 95;
    arena.elapsed = 3.;
    assert_eq!(camera.choose(&arena, None), 0);
    assert!(camera.showing_loss());
    arena.elapsed = 6.7;
    assert_eq!(camera.choose(&arena, None), 1);
    assert_eq!(camera.since(), Some(6.7));
    assert!(!camera.showing_loss());
    arena.elapsed = 15.;
    assert_eq!(camera.choose(&arena, None), 2);
    assert!(!camera.showing_loss());
    arena.pilots[2].health = 0;
    arena.elapsed = 16.;
    assert_eq!(camera.choose(&arena, None), 2);
    assert!(camera.showing_loss());
    arena.elapsed = 17.;
    assert_eq!(camera.choose(&arena, Some(1)), 1);
    assert!(!camera.showing_loss());
}

#[test]
fn manual_selection_holds_through_a_result_and_never_cuts_to_an_empty_seat() {
    let mut camera = crate::traffic::formation::Director::default();
    let mut arena = Arena::new(&[1, 2], true).unwrap();
    arena.winner = Some(2);
    assert_eq!(camera.choose(&arena, Some(1)), 1);
    arena.elapsed = 20.;
    assert_eq!(camera.choose(&arena, None), 1);
    assert_eq!(camera.since(), None);
    for pilot in &mut arena.pilots {
        pilot.health = 0;
    }
    arena.elapsed = 21.;
    assert_eq!(camera.choose(&arena, None), 1);
    arena.elapsed = 30.;
    assert_eq!(camera.choose(&arena, Some(0)), 1);
    assert_eq!(camera.since(), Some(21.));
}

#[test]
fn formation_requires_valid_teams_and_only_an_armed_pair_can_contest() {
    for invalid in [&[][..], &[0, 1], &[1, 3], &[1; 9]] {
        assert!(Arena::new(invalid, true).is_err());
    }
    assert!(!Arena::new(&[1; 8], true).unwrap().contested);
    assert!(!Arena::new(&[2, 1], false).unwrap().contested);
    assert!(Arena::new(&[2, 1], true).unwrap().contested);
}

#[test]
fn cannon_flash_duration_and_tracer_phase_follow_the_visual_source() {
    for rounds in 1..=500 {
        let visual = CannonFlash::Input {
            rounds: f64::from(rounds),
        }
        .project();
        assert_eq!(visual.duration, 0.07);
        assert_eq!(visual.tracer > 0., rounds % 4 == 0);
    }
}
