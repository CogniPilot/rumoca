use super::*;
use crate::audio::Mode;

fn voice(mode: Mode, slot: usize, rate: u32) -> Voice {
    Voice::new(
        Clip {
            samples: vec![1.; rate as usize].into(),
            rate,
        },
        Settings {
            mode,
            bus: Bus::Effects,
            bandpass: false,
            attack: 0.,
        },
        Arc::default(),
        rate,
        slot,
    )
}

fn advance(v: &mut Voice, frames: usize) {
    v.begin();
    for _ in 0..frames {
        v.mix(&mut [0.; 2]);
    }
}

#[test]
fn loop_slew_and_release_are_in_seconds_and_replay_uses_the_slot_phase() {
    for rate in [32_000, 48_000] {
        let frames = |ms| rate as usize * ms / 1000;
        let mut v = voice(Mode::Loop, 6, rate);
        let start = f64::from(rate) * 0.02; // slot six wraps through the end of the clip.
        assert!((v.cursor - start).abs() < 1e-6);
        v.signal.set(1., 0., 1., false);
        advance(&mut v, frames(40));
        assert!((v.gain - 0.632121).abs() < 1e-4);
        v.signal.set(1., 1., 2., false);
        advance(&mut v, frames(45));
        assert!((v.step - 1.632121).abs() < 1e-4);
        assert!((v.pan - (1. - (-45_f32 / 70.).exp())).abs() < 1e-4);
        let gain = v.gain;
        v.signal.set(0., 0., 1., false);
        advance(&mut v, frames(65));
        assert!((v.gain / gain - 0.367879).abs() < 1e-4);
        advance(&mut v, frames(435));
        assert_eq!(v.gain, 0.);
        assert!((v.cursor - start).abs() < 1e-6);
        v.signal.set(1., 0., 1., false);
        advance(&mut v, 1);
        assert!((v.cursor - start - 1.).abs() < 1e-6);
    }
}

#[test]
fn events_always_start_at_the_clip_origin_with_their_own_gain_slew() {
    let mut event = voice(Mode::Once, 6, 48_000);
    for _ in 0..2 {
        event.signal.set(1., 0., 1., true);
        advance(&mut event, 144);
        assert_eq!(event.cursor, 144.);
        assert!((event.gain - 0.632121).abs() < 1e-4);
        advance(&mut event, 48_000);
    }
}

#[test]
fn effects_master_slews_independently_of_cue_levels_and_music() {
    let engine = voice(Mode::Loop, 0, 48_000);
    engine.signal.set(1., 0., 1., false);
    let mut mixer = Mixer::new(vec![engine], 48_000);
    mixer.begin();
    let mut full = [0.; 2];
    for _ in 0..24_000 {
        full = [0.; 2];
        mixer.mix(&mut full);
    }
    mixer.set_master(0.);
    let music = [0.2, -0.1];
    let mut fading = music;
    for _ in 0..576 {
        fading = music;
        mixer.mix(&mut fading);
    }
    for i in 0..2 {
        assert!(((fading[i] - music[i]) / full[i] - 0.367879).abs() < 1e-4);
    }
}
