use super::*;
const LIBRARY: &str =
    include_str!("../../../../../modelica/packs/RumPakStd/Resources/Audio/index.json");

fn ocean() -> MusicPlayer {
    MusicPlayer::from_json(LIBRARY, "RumPakStd.Worlds.Ocean.World", 42).unwrap()
}

#[test]
fn station_comes_from_the_world_with_independent_explicit_choices() {
    let mut player = ocean();
    assert_eq!(player.genre(), "Tropical");
    assert!(!player.playing());
    assert!(player.list().all(|track| track.genre == "Tropical"));
    let station = player.genre().to_owned();
    player.restore(Some(""), None, false);
    assert_eq!(player.genre(), "");
    assert_eq!(player.list().count(), 13);
    assert!(player.list().all(Track::music));
    player.restore(Some("unknown"), Some("gone"), false);
    assert_eq!(player.genre(), station);
    let other = MusicPlayer::from_json(LIBRARY, "", 42).unwrap();
    assert_eq!(other.genre(), "");
}

#[test]
fn tape_controls_and_buttons_use_one_transport() {
    let mut player = ocean();
    let first = player.current().file.clone();
    assert!(player.action(Id::RadioPlay, None));
    assert_eq!(player.button(), 2);
    let revision = player.revision();
    assert!(player.transport(5));
    assert!(!player.playing());
    assert!(player.transport(5));
    assert!(player.playing());
    assert_eq!(revision, player.revision());
    assert!(player.transport(3));
    assert_ne!(first, player.current().file);
    assert!(player.action(Id::PreviousTrack, None));
    assert_eq!(first, player.current().file);
    assert_eq!(revision + 2, player.revision());
    assert!(player.transport(4));
    assert!(!player.playing());
    assert_eq!(revision + 3, player.revision());
    assert!(!player.transport(5));
    assert!(!player.action(Id::RadioGenre, Some("bad")));
    assert!(!player.action(Id::RadioTrack, Some("bad")));
    assert!(player.action(Id::RadioGenre, Some("Jazz")));
    assert_eq!(player.list().count(), 1);
    let revision = player.revision();
    player.action(Id::NextTrack, None);
    assert_eq!(revision + 1, player.revision());
}

#[test]
fn shuffle_does_not_interrupt_the_stream_or_repeat_at_the_boundary() {
    let mut player = ocean();
    player.restore(Some(""), None, false);
    let revision = player.revision();
    let first = player.current().file.clone();
    player.action(Id::Shuffle, None);
    assert!(player.shuffled());
    assert_eq!(player.current().file, first);
    assert_eq!(player.revision(), revision);
    let mut cycle = BTreeSet::new();
    for _ in 0..player.list().count() {
        let before = player.current().file.clone();
        assert!(cycle.insert(before.clone()));
        player.transport(3);
        assert_ne!(player.current().file, before);
    }
    player.reset();
    assert_eq!(player.genre(), "Tropical");
    assert!(!player.shuffled() && !player.playing());
}

#[test]
fn effects_external_links_and_parent_paths_are_never_playable() {
    for file in [
        "Effects/noise.opus",
        "Music/../sound.opus",
        "Music/p.m3u",
        "https://site/audio.opus",
    ] {
        let json = format!(r#"[{{"file":"{file}","genre":"Jazz"}}]"#);
        assert!(MusicPlayer::from_json(&json, "", 0).is_err());
    }
    let t = r#"{"file":"Music/a.opus","genre":"Jazz"}"#;
    assert!(MusicPlayer::from_json(&format!("[{t},{t}]"), "", 0).is_err());
    let player = ocean();
    assert_eq!(player.gain(120., false), 1.);
    assert_eq!(player.gain(50., true), 0.08);
}
