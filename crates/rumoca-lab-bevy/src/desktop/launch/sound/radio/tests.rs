use super::*;
use crate::launch::{catalog::Item, session::formation::Airframe};
use bevy::prelude::Transform;
use rumoca_lab::traffic::arena::Arena;

#[test]
fn uneven_flights_keep_the_named_checks_for_their_own_seats() {
    assert_eq!(
        assignments(&[1, 1, 1, 2], 4),
        [
            Some((0, true)),
            Some((1, true)),
            Some((3, false)),
            Some((2, true))
        ]
    );
    assert!(assignments(&[1], 0)[0].is_none());
}

#[test]
fn radio_equipment_resolves_only_registered_components() {
    for value in [r#"{"events":[],"voices":[]}"#, r#""unknown""#, "null"] {
        let entry = format!(r#"{{"matchRadio":{value}}}"#);
        assert!(serde_json::from_str::<Item>(&entry).is_err());
    }
    assert!(
        serde_json::from_str::<Item>("{}")
            .unwrap()
            .match_radio
            .voices
            .is_empty()
    );
}

#[test]
fn com2_plays_one_friendly_call_and_waits_for_the_callback() {
    let dir =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs/RumPakStd/Entities/F16");
    let item: Item =
        serde_json::from_slice(&std::fs::read(dir.join("model.json")).unwrap()).unwrap();
    let teams = [1, 1, 2, 2];
    let mut radio = Radio::default();
    radio.bind(&item.match_radio, &dir.join("Resources/Audio"), &teams);
    assert_eq!(radio.voices.len(), 4);
    for take in &radio.bank.voices {
        assert_eq!(take.cue.len(), radio.bank.events.len() + 1);
        for i in 0..radio.bank.events.len() {
            assert!(take.region(i).is_some());
        }
    }
    let planes = ["Falcon 1", "Falcon 2", "Viper 1", "Viper 2"]
        .into_iter()
        .map(|name| Airframe {
            name: name.into(),
            body: Default::default(),
            terrain_alert: false,
            pose: [0.; 7],
            links: Vec::new(),
            flow: Vec::new(),
        })
        .collect();
    let f = Snapshot::new(Arena::new(&teams, true).unwrap(), planes, 0, None);
    let eye = Transform::default();
    let mut l = Listener {
        eye: &eye,
        level: 1.,
        manual: false,
        speech: true,
        cockpit: true,
        now: 1.,
    };
    radio.update(&f, 1, true, &l);
    assert_eq!(radio.speaker, Some(0));
    assert_eq!(radio.calls.len(), 1);
    assert_eq!(radio.calls[0].seat, 1);
    // The first check is still playing when a report expires. Its replacement
    // must be able to reserve the channel once the cooldown has elapsed.
    radio.seed = 0;
    radio.say(&f, 1, "airborne", None);
    assert_eq!(radio.calls.len(), 2);
    l.now = 12.;
    radio.update(&f, 1, true, &l);
    assert_eq!(radio.speaker, Some(0));
    assert_eq!(radio.calls.len(), 1);
    assert_eq!(radio.calls[0].key.0, "check");
    radio.seed = 0;
    radio.say(&f, 1, "airborne", None);
    assert_eq!(radio.calls.len(), 2);
    radio.update(&f, 1, false, &l);
    assert!(radio.speaker.is_none());
    assert!(radio.calls.is_empty());
    radio.update(&f, 2, true, &l);
    assert_eq!(radio.speaker, Some(2));
    assert_eq!(radio.calls.len(), 1);
    assert_eq!(radio.calls[0].seat, 3);
}

#[test]
fn talking_is_driven_by_transitions_not_every_repeated_frame() {
    let mut history = vec![];
    let clear = State {
        health: 100,
        ..State::default()
    };
    let incoming = State {
        incoming: true,
        ..clear
    };
    for (a, b) in [
        (clear, incoming),
        (incoming, incoming),
        (incoming, clear),
        (clear, clear),
    ] {
        b.report(a, |kind| history.push(kind));
    }
    assert_eq!(history, ["incoming", "clear"]);
}

#[test]
fn reply_prefers_an_unoccupied_wingman_and_excludes_lost_pilots() {
    let seat = |i, health, team| {
        RadioReply {
            team,
            receiverTeam: 1.,
            health,
            previousHealth: 100.,
            seat: i,
            focus: 0.,
            speaker: 1.,
        }
        .project()
    };
    let live = |i| seat(i, 100., 1.).preference;
    assert!(live(2.) > live(0.) && live(0.) > live(1.));
    let lost = seat(2., 0., 1.);
    assert_eq!((lost.preference, lost.down, lost.out), (0., 1., 0.));
    let opponent = seat(3., 0., 2.);
    assert_eq!(
        (opponent.preference, opponent.down, opponent.out),
        (0., 0., 1.)
    );
}

#[test]
fn playback_windows_and_projectile_ids_keep_their_source_precision() {
    let sound = Take {
        clip: String::new(),
        cue: vec![105, 312, 312],
    };
    assert_eq!(sound.region(0), Some((1.05, 2.07)));
    assert_eq!(sound.region(1), None);
    let frame = SoundShot {
        id: 16_777_217.,
        seen: 16_777_216.,
        missile: 1.,
        owner: 1.,
        focus: 1.,
        cockpit: 1.,
        hasInterior: 1.,
    }
    .project();
    assert_eq!((frame.launch, frame.interior), (1., 1.));
}

#[test]
fn reports_keep_arrival_order_and_a_reply_cannot_name_itself() {
    assert_eq!(pick([1., 4., 4.].into_iter(), -1., None), Some(1));
    assert_eq!(pick([1., 4., 4.].into_iter(), 0., Some(1)), Some(2));
    assert_eq!(pick([0., 3.].into_iter(), 0., Some(1)), None);
}
