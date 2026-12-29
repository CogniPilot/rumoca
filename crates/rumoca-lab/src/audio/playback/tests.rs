use super::*;
use crate::actions::Id;
use std::time::Instant;

fn library() -> (PathBuf, MusicPlayer) {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../modelica/packs/RumPakStd/Resources/Audio");
    let index = std::fs::read_to_string(dir.join("index.json")).unwrap();
    (dir, MusicPlayer::from_json(&index, "", 123).unwrap())
}

#[test]
fn every_local_track_has_a_stereo_stream_and_a_finite_duration() {
    let (dir, player) = library();
    let mut count = 0;
    for track in player.list() {
        let path = dir.join(&track.file);
        let mut source = OpusStream::open(&path).unwrap();
        let time = source.duration(&path).unwrap();
        assert!(time > 1. && time.is_finite());
        assert_eq!(source.channels, 2);
        assert!(!source.next().unwrap().unwrap().is_empty());
        count += 1;
    }
    assert!(count >= 13);
}

fn consume(bus: &mut Bus, rate: u32, seconds: f32) -> (f64, f64) {
    let deadline = Instant::now() + Duration::from_secs(5);
    let mut energy = 0.;
    let mut stereo = 0.;
    bus.begin();
    let end = bus.frames + (seconds * rate as f32) as u64;
    while bus.frames < end {
        assert!(
            Instant::now() < deadline,
            "worker stalled at {} frames",
            bus.frames
        );
        let before = bus.frames;
        bus.begin();
        for _ in 0..BLOCK {
            let mut frame = [0.; 2];
            bus.mix(&mut frame);
            let [left, right] = frame.map(f64::from);
            stereo += (left - right).powi(2);
            energy += left.powi(2) + right.powi(2);
        }
        bus.finish(rate);
        if before == bus.frames {
            std::thread::sleep(Duration::from_millis(1));
        }
    }
    (energy, stereo)
}

#[test]
fn streaming_preserves_stereo_and_playhead_at_both_device_rates() {
    for rate in [44_100, 48_000] {
        let (dir, mut player) = library();
        let (mut control, worker, mut bus) = channel();
        let task = std::thread::spawn(move || worker.run(rate));
        assert!(player.action(Id::RadioPlay, None));
        assert_eq!(control.update(&player, &dir, true, 0.5), Status::Active);
        let (energy, stereo) = consume(&mut bus, rate, 6.);
        assert!(
            energy > 0.01 && stereo > 0.001,
            "missing stereo output {energy} {stereo}"
        );
        let (time, duration) = control.position();
        assert!((6.0..6.01).contains(&time) && duration > time);
        assert!(player.transport(5));
        assert_eq!(control.update(&player, &dir, true, 0.5), Status::Paused);
        bus.begin();
        let mut silent = [0.; 2];
        for _ in 0..2048 {
            bus.mix(&mut silent);
        }
        bus.finish(rate);
        assert_eq!(silent, [0.; 2]);
        assert_eq!(control.position().0, time);
        assert!(player.transport(5));
        assert_eq!(control.update(&player, &dir, false, 0.5), Status::Paused);
        assert_eq!(control.update(&player, &dir, true, 0.5), Status::Active);
        consume(&mut bus, rate, 0.1);
        assert!(control.position().0 > time);
        assert!(player.action(Id::NextTrack, None));
        assert_eq!(control.update(&player, &dir, true, 0.5), Status::Active);
        consume(&mut bus, rate, 0.1);
        assert!(control.position().0 < 0.11);
        assert!(player.transport(4));
        assert_eq!(control.update(&player, &dir, true, 0.5), Status::Paused);
        assert_eq!(control.position(), (0., 0.));
        drop(control);
        task.join().unwrap();
    }
}

#[test]
fn end_marker_behind_queued_samples_is_observed_once_and_never_during_pause() {
    let (dir, mut player) = library();
    let (mut control, mut worker, mut bus) = channel();
    player.transport(2);
    assert_eq!(control.update(&player, &dir, true, 0.5), Status::Active);
    let id = worker.requests.recv().unwrap().id;
    let mut last = Block::empty(id);
    last.len = 1;
    assert!(worker.send(last) && worker.send(Block::empty(id)));
    bus.begin();
    bus.mix(&mut [0.; 2]);
    assert_eq!(control.update(&player, &dir, false, 0.5), Status::Paused);
    bus.begin();
    bus.mix(&mut [0.; 2]);
    assert_eq!(control.update(&player, &dir, true, 0.5), Status::Active);
    bus.begin();
    bus.mix(&mut [0.; 2]);
    assert_eq!(control.update(&player, &dir, true, 0.5), Status::Ended);
    assert!(player.action(Id::NextTrack, None));
    assert_eq!(control.update(&player, &dir, true, 0.5), Status::Active);
    assert_ne!(worker.requests.recv().unwrap().id, id);
}

#[test]
fn a_missing_clip_can_be_retried_without_reopening_the_session() {
    let (dir, mut player) = library();
    let (mut control, worker, mut bus) = channel();
    let task = std::thread::spawn(move || worker.run(48_000));
    player.transport(2);
    let missing = dir.join("missing");
    let start = Instant::now();
    while control.update(&player, &missing, true, 1.) != Status::Failed {
        assert!(start.elapsed() < Duration::from_secs(4));
        std::thread::sleep(Duration::from_millis(1));
    }
    player.fail();
    assert!(player.transport(2));
    assert_eq!(control.update(&player, &dir, true, 1.), Status::Active);
    consume(&mut bus, 48_000, 0.2);
    drop(control);
    task.join().unwrap();
}
