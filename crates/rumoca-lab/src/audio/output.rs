use super::{
    ClipPath, Emitter, Mode,
    clip::{Clip, Result},
    cues,
    mixer::{Bus, Mixer, Settings, Signal, Voice},
    playback,
};
use crate::{Panel, Readout};
use cpal::{
    Device, FromSample, SampleFormat, SizedSample, Stream, StreamConfig, StreamError,
    traits::{DeviceTrait, HostTrait, StreamTrait},
};
use std::{
    collections::BTreeMap,
    path::PathBuf,
    sync::{
        Arc,
        atomic::{AtomicU32, Ordering},
    },
    thread,
};

struct Channel {
    source: Emitter,
    drive: usize,
    gate: Option<usize>,
    cabin_open: Option<usize>,
    history: cues::History,
    mute_after: Option<usize>,
    control: Arc<Signal>,
}

impl Channel {
    fn bind(source: Emitter, readouts: &[Readout]) -> Option<Self> {
        let slot = |name| readouts.iter().position(|r| r.output_name == name);
        Some(Self {
            drive: slot(source.output)?,
            gate: slot(source.gate),
            cabin_open: slot(source.cabin_open),
            history: cues::History::default(),
            mute_after: slot(source.mute_after),
            source,
            control: Arc::default(),
        })
    }

    fn update(&mut self, values: &[f64], distance: f64, pan: f32, volume: f32) {
        let Some(&value) = values.get(self.drive).filter(|value| value.is_finite()) else {
            self.control.set(0., 0., 1., false);
            return;
        };
        let s = self.source;
        let read = |i: usize| values.get(i).copied().filter(|v| v.is_finite());
        let gate = self.gate.map_or(1., |i| read(i).unwrap_or(0.));
        let mute = self.mute_after.and_then(read).unwrap_or(-1.);
        let Some(cue) = self.history.observe(s.mode, value, gate, mute, volume > 0.) else {
            self.control.set(0., 0., 1., false);
            return;
        };
        let (distance, pan) = if s.voice { (0., 0.) } else { (distance, pan) };
        let opening = self.cabin_open.and_then(read).unwrap_or(0.);
        let mix = cues::mix(&s, &cue, distance, pan, opening);
        let trigger = mix.gain > 0.
            && match s.mode {
                Mode::Loop => cue.opened && s.attack > 0.,
                Mode::Once | Mode::Rising => cue.fire,
            };
        self.control.frequency(mix.frequency);
        self.control
            .set(mix.gain * volume, mix.pan, mix.speed, trigger);
    }
}

/// A controllable source in the session mixer. A clone shares its playback signal.
#[derive(Clone)]
pub struct Track {
    signal: Arc<Signal>,
    settings: Settings,
    path: PathBuf,
}

impl Track {
    pub fn new(path: PathBuf, looping: bool) -> Self {
        Self {
            signal: Arc::default(),
            path,
            settings: Settings {
                mode: if looping { Mode::Loop } else { Mode::Once },
                bus: Bus::Effects,
                attack: 0.,
                bandpass: false,
            },
        }
    }

    /// Priority sounds bypass the effects attenuator. Spoken lines also wait for the speaker.
    pub fn priority(mut self, speech: bool) -> Self {
        self.settings.bus = Bus::priority(speech, self.settings.mode);
        self
    }

    /// Keep the current cursor, or restart a one-shot at the next buffer boundary.
    pub fn present(&self, gain: f32, pan: f32, trigger: bool) {
        self.signal
            .set(gain.clamp(0., 1.), pan.clamp(-1., 1.), 1., trigger);
    }

    /// One-shots remain pending until the audio callback reaches the end of the clip.
    pub fn pending(&self) -> bool {
        self.settings.mode == Mode::Once && self.signal.pending()
    }

    /// A queued or missing recording does not take priority over music.
    pub fn audible(&self) -> bool {
        self.signal.audible()
    }

    /// Play one complete line from a bank of concatenated recordings.
    pub fn play_region(&self, offset: f32, duration: f32, gain: f32) {
        if offset.is_finite() && offset >= 0. && duration.is_finite() && duration >= 0.001 {
            self.signal.region(offset, duration);
            self.present(gain, 0., true);
        }
    }
}

/// A session owns one output. Dropping it disconnects the stream, even between simulation ticks.
pub struct Output {
    channels: Vec<Channel>,
    master: Arc<AtomicU32>,
    priority: Vec<Arc<Signal>>,
    voice_enabled: bool,
    pub music: playback::Playback,
}

impl Output {
    pub fn start(panel: &Panel, locate: impl Fn(ClipPath<'_>) -> Option<PathBuf>) -> Option<Self> {
        Self::start_with(panel, locate, std::iter::empty())
    }

    pub fn start_with<'a>(
        panel: &Panel,
        locate: impl Fn(ClipPath<'_>) -> Option<PathBuf>,
        tracks: impl IntoIterator<Item = &'a Track>,
    ) -> Option<Self> {
        Self::session(Some(panel), locate, tracks, false)
    }

    /// A station can be used even when a world has no sound emitters.
    pub fn session<'a>(
        panel: Option<&Panel>,
        locate: impl Fn(ClipPath<'_>) -> Option<PathBuf>,
        tracks: impl IntoIterator<Item = &'a Track>,
        station: bool,
    ) -> Option<Self> {
        Self::session_with_receiver(panel, locate, tracks, std::iter::empty(), station)
    }

    /// Assign loop slots in browser attachment order. The receiver loads
    /// after the landscape, match and telemetry emitters have been attached.
    pub fn session_with_receiver<'a>(
        panel: Option<&Panel>,
        locate: impl Fn(ClipPath<'_>) -> Option<PathBuf>,
        tracks: impl IntoIterator<Item = &'a Track>,
        receiver: impl IntoIterator<Item = &'a Track>,
        station: bool,
    ) -> Option<Self> {
        let channels: Vec<_> = panel
            .into_iter()
            .flat_map(|p| p.audio.iter().filter_map(|&s| Channel::bind(s, p.readouts)))
            .collect();
        let track = |t: &Track| (t.settings, t.signal.clone(), t.path.clone());
        let telemetry = channels.iter().filter_map(|c| {
            let path = locate(ClipPath::parse(c.source.clip)?)?;
            Some((Settings::from(c.source), c.control.clone(), path))
        });
        let bindings: Vec<_> = tracks
            .into_iter()
            .map(track)
            .chain(telemetry)
            .chain(receiver.into_iter().map(track))
            .collect();
        if bindings.is_empty() && !station {
            return None;
        }
        let priority = bindings
            .iter()
            .filter(|(source, _, _)| source.bus != Bus::Effects)
            .map(|(_, signal, _)| signal.clone())
            .collect();
        let (music, worker, bus) = playback::channel();
        let master = Arc::new(AtomicU32::new(1_f32.to_bits()));
        let stream_gain = master.clone();
        let task = thread::Builder::new()
            .name("rumoca-audio".into())
            .spawn(move || match open(bindings, bus, station, stream_gain) {
                Ok((_stream, rate)) => worker.run(rate),
                Err(error) => eprintln!("Audio output unavailable: {error}"),
            });
        if let Err(error) = task {
            eprintln!("Audio thread unavailable: {error}");
            return None;
        }
        Some(Self {
            channels,
            master,
            priority,
            voice_enabled: true,
            music,
        })
    }

    pub fn speaking(&self) -> bool {
        self.voice_enabled
            && self
                .channels
                .iter()
                .any(|c| c.source.voice && c.control.audible())
    }

    /// Music follows the active priority bus, excluding speech still waiting to play.
    pub fn priority_playing(&self) -> bool {
        self.priority.iter().any(|signal| signal.audible())
    }

    pub fn set_voice(&mut self, enabled: bool) {
        self.voice_enabled = enabled;
    }

    /// The session effects and priority buses share a fader independent of music.
    pub fn set_effects_level(&self, gain: f32) {
        self.master
            .store(gain.clamp(0., 1.).to_bits(), Ordering::Relaxed);
    }

    pub fn present(&mut self, observations: &[f64], distance: f32, pan: f32, volume: f32) {
        for channel in &mut self.channels {
            let gain = if channel.source.voice && !self.voice_enabled {
                0.
            } else {
                volume.clamp(0., 1.)
            };
            channel.update(observations, f64::from(distance), pan, gain);
        }
    }
}

fn open(
    bindings: Vec<(Settings, Arc<Signal>, PathBuf)>,
    bus: playback::Bus,
    station: bool,
    master: Arc<AtomicU32>,
) -> Result<(Stream, u32)> {
    let device = cpal::default_host()
        .default_output_device()
        .ok_or("No output device")?;
    let config = device.default_output_config()?;
    let mut clips = BTreeMap::new();
    let mut voices = Vec::new();
    for (slot, (source, signal, file)) in bindings.into_iter().enumerate() {
        let clip = clips.entry(file.clone()).or_insert_with(|| {
            Clip::load(&file)
                .inspect_err(|e| eprintln!("Cannot load {}: {e}", file.display()))
                .ok()
        });
        if let Some(clip) = clip {
            voices.push(Voice::new(
                clip.clone(),
                source,
                signal,
                config.sample_rate(),
                slot,
            ));
        }
    }
    if voices.is_empty() && !station {
        return Err("Missing audio clips".into());
    }
    let format = config.sample_format();
    let config = config.config();
    let output = match format {
        SampleFormat::F32 => stream::<f32>(&device, &config, voices, bus, master),
        SampleFormat::F64 => stream::<f64>(&device, &config, voices, bus, master),
        SampleFormat::I16 => stream::<i16>(&device, &config, voices, bus, master),
        SampleFormat::U16 => stream::<u16>(&device, &config, voices, bus, master),
        SampleFormat::I32 => stream::<i32>(&device, &config, voices, bus, master),
        _ => Err(format!("Unsupported output format {format:?}").into()),
    }?;
    Ok((output, config.sample_rate))
}

fn stream_errors(bus: &playback::Bus) -> impl FnMut(StreamError) + Send + 'static {
    let disconnect = bus.disconnect_handler();
    let mut warned = false;
    move |error| {
        // CPAL can resume callbacks on the same stream after an underrun.
        if matches!(error, StreamError::BufferUnderrun) {
            if !warned {
                eprintln!("Audio buffer underrun. Keeping the output stream open for recovery.");
                warned = true;
            }
            return;
        }
        disconnect();
        eprintln!("Audio output stopped: {error}");
    }
}

fn stream<T: SizedSample + FromSample<f32>>(
    device: &Device,
    config: &StreamConfig,
    voices: Vec<Voice>,
    mut music: playback::Bus,
    master: Arc<AtomicU32>,
) -> Result<Stream> {
    let channels = usize::from(config.channels);
    let rate = config.sample_rate;
    let mut mixer = Mixer::new(voices, rate);
    let handle_error = stream_errors(&music);
    let output = device.build_output_stream(
        config,
        move |samples: &mut [T], _| {
            mixer.set_master(f32::from_bits(master.load(Ordering::Relaxed)));
            music.begin();
            render(samples, channels, &mut mixer, Some(&mut music));
            music.finish(rate);
        },
        handle_error,
        None,
    )?;
    output.play()?;
    Ok(output)
}

fn render<T: SizedSample + FromSample<f32>>(
    samples: &mut [T],
    channels: usize,
    mixer: &mut Mixer,
    mut music: Option<&mut playback::Bus>,
) {
    mixer.begin();
    for frame in samples.chunks_exact_mut(channels) {
        let mut stereo = [0.; 2];
        if let Some(bus) = &mut music {
            bus.mix(&mut stereo);
        }
        mixer.mix(&mut stereo);
        let [l, r] = stereo.map(|v| v.clamp(-1., 1.));
        if let [left, right, rest @ ..] = frame {
            *left = T::from_sample(l);
            *right = T::from_sample(r);
            rest.fill(T::EQUILIBRIUM);
        } else {
            frame[0] = T::from_sample((l + r) * 0.5);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    #[test]
    fn underruns_preserve_playback_until_the_device_is_lost() {
        let (playback, _worker, bus) = playback::channel();
        let mut report = stream_errors(&bus);
        report(StreamError::BufferUnderrun);
        report(StreamError::BufferUnderrun);
        assert!(!playback.unavailable());
        report(StreamError::DeviceNotAvailable);
        assert!(playback.unavailable());
    }

    fn load(entity: &str, name: &str) -> (Channel, Clip, Vec<f64>) {
        let panel = Panel::for_entity(entity).unwrap();
        let source = *panel.audio.iter().find(|s| s.clip.ends_with(name)).unwrap();
        let channel = Channel::bind(source, panel.readouts).unwrap();
        let packs = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs");
        let local = packs
            .join("RumPakStd/Entities")
            .join(entity)
            .join("Resources/Audio");
        let path = ClipPath::parse(source.clip)
            .unwrap()
            .resolve(&packs, &local);
        let clip = Clip::load(&path).unwrap();
        (channel, clip, vec![-1.; panel.readouts.len()])
    }

    fn voice(channel: &Channel, clip: Clip) -> Voice {
        Voice::new(
            clip,
            channel.source.into(),
            channel.control.clone(),
            48_000,
            0,
        )
    }

    fn mixer(channel: &Channel, clip: Clip) -> Mixer {
        Mixer::new(vec![voice(channel, clip)], 48_000)
    }

    fn energy(voices: &mut Mixer, frames: usize) -> [f32; 2] {
        let mut buf = vec![0f32; 2 * frames];
        render(&mut buf, 2, voices, None);
        assert!(buf.iter().all(|v| v.is_finite() && v.abs() <= 1.));
        [0, 1].map(|i| buf.iter().skip(i).step_by(2).map(|v| v * v).sum())
    }

    fn await_retirement(voices: &mut Mixer) {
        let [retire] = cues::envelope(0, ["retireAfter"]);
        energy(voices, (retire * 48_000.).round() as usize);
    }

    #[test]
    fn landscape_loops_follow_the_eye_local_height_sun_and_effects_bus() {
        use crate::actions::effects_level;

        let field: crate::audio::Ambience = serde_json::from_value(serde_json::json!({
            "outdoor":"modelica://RumPakStd/Resources/Audio/Effects/outdoor-ambiance.opus",
            "city":"modelica://RumPakStd/Resources/Audio/Effects/city-outside.opus",
            "wind":"modelica://RumPakStd/Resources/Audio/Effects/wind-whoosh.opus",
            "crickets":"modelica://RumPakStd/Resources/Audio/Effects/crickets.opus",
            "width":200, "side":2, "ground":[100,200,100,200], "urban":[0,0,1,1]
        }))
        .unwrap();
        let packs = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs");
        let tracks: [Track; 4] = field
            .bind(&packs, Path::new(""))
            .unwrap()
            .try_into()
            .ok()
            .unwrap();
        let clips = tracks
            .each_ref()
            .map(|track| Clip::load(&track.path).unwrap());
        let make_mixer = || {
            let voices = tracks
                .iter()
                .zip(&clips)
                .enumerate()
                .map(|(slot, (track, clip))| {
                    assert_eq!(track.settings.mode, Mode::Loop);
                    assert!(track.settings.bus == Bus::Effects);
                    Voice::new(
                        clip.clone(),
                        track.settings,
                        track.signal.clone(),
                        48_000,
                        slot,
                    )
                })
                .collect();
            Mixer::new(voices, 48_000)
        };
        let mut mixer = make_mixer();
        let mut listen = |eye, sun, level| {
            field.present(&tracks, eye, sun, [0.; 2], level);
            let [left, right] = energy(&mut mixer, 24_000);
            assert!((left - right).abs() < 1e-5);
            (tracks.each_ref().map(Track::audible), left)
        };
        let garden = Some([100., 202., -100.]);
        let day = listen(garden, 1., 1.);
        assert!(day.1 > 0.);
        assert_eq!(day.0, [true, false, true, false]);
        assert_eq!(listen(garden, -1., 1.).0, [false, false, true, true]);
        assert_eq!(
            listen(Some([300., 202., -200.]), 0., 1.).0,
            [true, false, true, true]
        );
        assert_eq!(
            listen(Some([100., 202., 100.]), -1., 1.).0,
            [false, true, true, false]
        );
        assert_eq!(
            listen(Some([0., 152., 0.]), 1., 1.).0,
            [true, true, true, false]
        );
        assert_eq!(
            listen(Some([-100., 202., -100.]), 1., 1.).0,
            [false, false, true, false]
        );
        for level in [
            effects_level(false, true, true, 100.),
            effects_level(true, false, true, 100.),
            effects_level(true, true, false, 100.),
            effects_level(true, true, true, 0.),
        ] {
            assert_eq!(listen(garden, 1., level.gain).0, [false; 4]);
        }
        assert_eq!(listen(None, 1., 1.), ([false; 4], 0.));
        let half = effects_level(true, true, true, 50.);
        assert_eq!(listen(garden, 1., half.gain).0, day.0);
        assert!((energy(&mut make_mixer(), 24_000)[0] / day.1 - 0.25).abs() < 1e-4);
    }

    #[test]
    fn an_event_source_plays_only_the_selected_recording_then_rearms() {
        let (_, mut clip, _) = load("F16", "/impact.opus");
        let track = Track::new(PathBuf::new(), false);
        let rate = clip.rate;
        let mut data = vec![0.5_f32; (rate * 2) as usize];
        data[..rate as usize].fill(-0.5);
        clip.samples = data.into();
        let mut voices = Mixer::new(
            vec![Voice::new(
                clip,
                track.settings,
                track.signal.clone(),
                rate,
                0,
            )],
            rate,
        );
        assert_eq!(energy(&mut voices, 1200), [0.; 2]);
        for (start, sign) in [(1., 1.), (0., -1.)] {
            track.play_region(start, 0.25, 1.);
            assert!(track.pending());
            assert!(!track.audible());
            let mut stereo = vec![0f32; rate as usize];
            render(&mut stereo, 2, &mut voices, None);
            assert!(track.audible());
            assert_eq!(energy(&mut voices, 16), [0., 0.]);
            assert!(!track.audible());
            assert!(!track.pending());
            assert!(stereo[10000] * sign > 0.3);
            assert!(stereo[(rate / 2) as usize..].iter().all(|&s| s == 0.));
        }
    }

    #[test]
    fn ground_impact_plays_once_then_rearms_after_respawn() {
        let (mut impact, clip, mut values) = load("F16", "/impact.opus");
        assert_eq!(clip.samples.len(), 129600);
        let mut voices = mixer(&impact, clip);
        let hit = impact.drive;
        let water = impact.mute_after.unwrap();
        let mut play = |stamp, water_stamp, volume| {
            values[hit] = stamp;
            values[water] = water_stamp;
            impact.update(&values, 0., 0., volume);
            energy(&mut voices, 130000)[0]
        };
        assert_eq!(play(-1., -1., 1.), 0.);
        assert!(play(0., -1., 1.) > 1.);
        assert_eq!(play(0., -1., 1.), 0.);
        assert_eq!(play(-1., -1., 1.), 0.);
        assert_eq!(play(5., 5., 1.), 0.);
        assert_eq!(play(5., -1., 1.), 0.);
        assert_eq!(play(-1., -1., 1.), 0.);
        assert_eq!(play(5., -1., 0.), 0.);
        assert_eq!(play(5., -1., 1.), 0.);
        assert_eq!(play(-1., -1., 1.), 0.);
        assert!(play(5., -1., 1.) > 1.);
    }

    #[test]
    fn simultaneous_f16_calls_share_a_speaker() {
        let (mut altitude, first, mut values) = load("F16", "alert-altitude.opus");
        let (mut terrain, second, _) = load("F16", "alert-terrain.opus");
        let length = first.samples.len();
        let mut voices = Mixer::new(
            vec![voice(&altitude, first), voice(&terrain, second)],
            48_000,
        );
        for level in [0., 1.] {
            values[altitude.drive] = level;
            values[terrain.drive] = level;
            altitude.update(&values, 0., 0., 1.);
            terrain.update(&values, 0., 0., 1.);
            energy(&mut voices, 480);
        }
        assert!(altitude.control.audible());
        assert!(!terrain.control.audible());
        assert!(terrain.control.pending());
        assert!(energy(&mut voices, length - 480)[0] > 1.);
        assert!(!altitude.control.pending());
        assert!(!altitude.control.audible());
        let gap = (cues::priority(false)[0] * 48_000.).round() as usize;
        assert_eq!(energy(&mut voices, gap), [0.; 2]);
        energy(&mut voices, 480);
        assert!(terrain.control.audible());
        assert!(energy(&mut voices, 96_000)[0] > 1.);
        assert!(!terrain.control.pending());
    }

    #[test]
    fn muted_calls_leave_the_speaker_and_do_not_resume_after_retuning() {
        let (mut altitude, alert, mut values) = load("F16", "alert-altitude.opus");
        let radio = Track::new(PathBuf::new(), false).priority(true);
        let transmission = Voice::new(
            alert.clone(),
            radio.settings,
            radio.signal.clone(),
            48_000,
            0,
        );
        let mut mixer = Mixer::new(vec![voice(&altitude, alert), transmission], 48_000);
        let warning = altitude.control.clone();
        let mut update = |reading, volume| {
            values[altitude.drive] = reading;
            altitude.update(&values, 0., 0., volume);
        };
        update(0., 1.);
        radio.play_region(0., 1., 1.);
        energy(&mut mixer, 480);
        assert!(radio.audible());
        update(1., 1.);
        energy(&mut mixer, 480);
        assert!(warning.pending() && !warning.audible());
        update(1., 0.);
        radio.present(0., 0., false);
        assert_eq!(energy(&mut mixer, 480), [0.; 2]);
        assert!(!radio.audible() && !radio.pending());
        assert!(!warning.pending());
        update(1., 1.);
        radio.present(1., 0., false);
        assert_eq!(energy(&mut mixer, 96_000), [0.; 2]);
        radio.play_region(0., 1., 1.);
        assert!(energy(&mut mixer, 48_000)[0] > 1.);
        assert!(!radio.pending());
    }

    #[test]
    fn a_priority_tone_and_speech_can_overlap_and_duck_only_the_effects() {
        let engine = Track::new(PathBuf::new(), true);
        let tone = Track::new(PathBuf::new(), true).priority(false);
        let radio = Track::new(PathBuf::new(), false).priority(true);
        let voice = |track: &Track, value| {
            let clip = Clip {
                samples: vec![value; 96_000].into(),
                rate: 48_000,
            };
            Voice::new(clip, track.settings, track.signal.clone(), 48_000, 0)
        };
        let mut mixer = Mixer::new(
            vec![voice(&engine, 0.5), voice(&tone, 0.5), voice(&radio, 0.)],
            48_000,
        );
        engine.present(1., -1., false);
        energy(&mut mixer, 24_000);
        let [full, _] = energy(&mut mixer, 480);
        radio.play_region(0., 1.5, 1.);
        energy(&mut mixer, 24_000);
        let [reduced, _] = energy(&mut mixer, 480);
        let duck = cues::priority(true)[1];
        assert!(((reduced / full).sqrt() - duck).abs() < 0.001);
        tone.present(1., 1., false);
        energy(&mut mixer, 24_000);
        assert!(tone.audible() && radio.audible());
        let [_, loud] = energy(&mut mixer, 480);
        assert!((loud / full - 1.).abs() < 0.001);
        tone.present(0., 1., false);
        energy(&mut mixer, 144_000);
        let [restored, _] = energy(&mut mixer, 480);
        assert!((restored / full - 1.).abs() < 0.002);
    }

    #[test]
    fn voice_check_only_sounds_when_starting_and_is_centered() {
        let (mut call, clip, mut values) = load("F16", "alert-flight-control.opus");
        let mut voices = mixer(&call, clip);
        let mut play = |power, volume| {
            values[call.drive] = power;
            call.update(&values, 1e5, -1., volume);
            energy(&mut voices, 100_000)
        };
        assert_eq!(play(0.5, 1.), [0.; 2]);
        assert_eq!(play(0., 1.), [0.; 2]);
        let [left, right] = play(0.09, 1.);
        assert!(left > 1. && (left - right).abs() < 1e-3);
        assert_eq!(play(0.9, 1.), [0.; 2]);
        assert_eq!(play(1., 1.), [0.; 2]);
        assert_eq!(play(0., 1.), [0.; 2]);
        assert_eq!(play(0.09, 0.), [0.; 2]);
        assert_eq!(play(0.09, 1.), [0.; 2]);
        assert_eq!(play(0., 1.), [0.; 2]);
        assert!(play(0.09, 1.)[0] > 1.);
    }

    #[test]
    fn engine_requires_power_and_stops_on_impact() {
        let (mut idle, clip, mut values) = load("F16", "engine-idle.opus");
        let mut voices = mixer(&idle, clip);
        values[idle.drive] = 0.;
        idle.update(&values, 0., 0., 1.);
        assert_eq!(energy(&mut voices, 4800), [0.; 2]);
        values[idle.gate.unwrap()] = 1.;
        idle.update(&values, 8., -1., 1.);
        energy(&mut voices, 24_000);
        let [left, right] = energy(&mut voices, 48000);
        assert!(left > 0.01 && right < 0.0001);
        values[idle.mute_after.unwrap()] = 8.;
        idle.update(&values, 0., -1., 1.);
        await_retirement(&mut voices);
        assert_eq!(energy(&mut voices, 4800), [0.; 2]);
    }

    #[test]
    fn wav_loop_obeys_range_and_master_volume() {
        let (mut tires, clip, mut values) = load("Defender110", "tire-roll.opus");
        let mut voices = mixer(&tires, clip);
        values[tires.drive] = 20.;
        tires.update(&values, 1e6, 1., 1.);
        assert_eq!(energy(&mut voices, 4800), [0.; 2]);
        tires.update(&values, 1., 1., 0.5);
        energy(&mut voices, 24_000);
        let [left, right] = energy(&mut voices, 4800);
        assert!(right > 0.00001 && left < 0.00001);
        tires.update(&values, 1., 1., 0.);
        await_retirement(&mut voices);
        assert_eq!(energy(&mut voices, 4800), [0.; 2]);
    }
}
