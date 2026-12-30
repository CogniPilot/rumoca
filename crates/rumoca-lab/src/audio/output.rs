use super::{
    ClipPath, Emitter, Mode,
    clip::{Clip, Result},
    cues,
    mixer::{Bus, Mixer, Settings, Signal, Voice},
    playback,
};
use crate::{Panel, Readout};
use cpal::{
    Device, FromSample, SampleFormat, SizedSample, Stream, StreamConfig,
    traits::{DeviceTrait, HostTrait, StreamTrait},
};
use std::{collections::BTreeMap, path::PathBuf, sync::Arc, thread};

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
        self.control.cabin(mix.cabin);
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
                bandpass: 0.,
                cabin_cutoff: 0.,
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
        let channels: Vec<_> = panel
            .into_iter()
            .flat_map(|p| p.audio.iter().filter_map(|&s| Channel::bind(s, p.readouts)))
            .collect();
        let bindings: Vec<_> = channels
            .iter()
            .filter_map(|c| {
                let path = locate(ClipPath::parse(c.source.clip)?)?;
                Some((Settings::from(c.source), c.control.clone(), path))
            })
            .chain(
                tracks
                    .into_iter()
                    .map(|t| (t.settings, t.signal.clone(), t.path.clone())),
            )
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
        let task = thread::Builder::new()
            .name("rumoca-audio".into())
            .spawn(move || match open(bindings, bus, station) {
                Ok((_stream, rate)) => worker.run(rate),
                Err(error) => eprintln!("Audio output unavailable: {error}"),
            });
        if let Err(error) = task {
            eprintln!("Audio thread unavailable: {error}");
            return None;
        }
        Some(Self {
            channels,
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
) -> Result<(Stream, u32)> {
    let device = cpal::default_host()
        .default_output_device()
        .ok_or("No output device")?;
    let config = device.default_output_config()?;
    let mut clips = BTreeMap::new();
    let mut voices = Vec::new();
    for (source, signal, file) in bindings {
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
            ));
        }
    }
    if voices.is_empty() && !station {
        return Err("Missing audio clips".into());
    }
    let format = config.sample_format();
    let config = config.config();
    let output = match format {
        SampleFormat::F32 => stream::<f32>(&device, &config, voices, bus),
        SampleFormat::F64 => stream::<f64>(&device, &config, voices, bus),
        SampleFormat::I16 => stream::<i16>(&device, &config, voices, bus),
        SampleFormat::U16 => stream::<u16>(&device, &config, voices, bus),
        SampleFormat::I32 => stream::<i32>(&device, &config, voices, bus),
        _ => Err(format!("Unsupported output format {format:?}").into()),
    }?;
    Ok((output, config.sample_rate))
}

fn stream<T: SizedSample + FromSample<f32>>(
    device: &Device,
    config: &StreamConfig,
    voices: Vec<Voice>,
    mut music: playback::Bus,
) -> Result<Stream> {
    let channels = usize::from(config.channels);
    let rate = config.sample_rate;
    let mut mixer = Mixer::new(voices, rate);
    let failed = music.disconnect_handler();
    let output = device.build_output_stream(
        config,
        move |samples: &mut [T], _| {
            music.begin();
            render(samples, channels, &mut mixer, Some(&mut music));
            music.finish(rate);
        },
        move |e| {
            failed();
            eprintln!("Audio output stopped: {e}");
        },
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

    fn load(entity: &str, name: &str) -> (Channel, Clip, Vec<f64>) {
        let panel = Panel::for_entity(entity).unwrap();
        let source = *panel.audio.iter().find(|s| s.clip.ends_with(name)).unwrap();
        let channel = Channel::bind(source, panel.readouts).unwrap();
        let packs = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../modelica/packs");
        let path = match ClipPath::parse(source.clip).unwrap() {
            ClipPath::Entity(file) => packs
                .join("RumPakStd/Entities")
                .join(entity)
                .join("Resources/Audio")
                .join(file),
            ClipPath::Shared { package, file } => packs
                .join(package)
                .join("Resources/Audio/Effects")
                .join(file),
        };
        let clip = Clip::load(&path).unwrap();
        (channel, clip, vec![-1.; panel.readouts.len()])
    }

    fn voice(channel: &Channel, clip: Clip) -> Voice {
        Voice::new(clip, channel.source.into(), channel.control.clone(), 48_000)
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

    #[test]
    fn an_event_source_plays_only_the_selected_recording_then_rearms() {
        let (_, mut clip, _) = load("F16", "/impact.wav");
        let track = Track::new(PathBuf::new(), false);
        let rate = clip.rate;
        let mut data = vec![0.5_f32; (rate * 2) as usize];
        data[..rate as usize].fill(-0.5);
        clip.samples = data.into();
        let mut voices = Mixer::new(
            vec![Voice::new(clip, track.settings, track.signal.clone(), rate)],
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
        let (mut impact, clip, mut values) = load("F16", "/impact.wav");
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
        let transmission = Voice::new(alert.clone(), radio.settings, radio.signal.clone(), 48_000);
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
                samples: vec![value; 48_000].into(),
                rate: 48_000,
            };
            Voice::new(clip, track.settings, track.signal.clone(), 48_000)
        };
        let mut mixer = Mixer::new(
            vec![voice(&engine, 0.5), voice(&tone, 0.5), voice(&radio, 0.)],
            48_000,
        );
        engine.present(1., -1., false);
        energy(&mut mixer, 12_000);
        let [full, _] = energy(&mut mixer, 480);
        radio.play_region(0., 1., 1.);
        energy(&mut mixer, 24_000);
        let [reduced, _] = energy(&mut mixer, 480);
        let duck = cues::priority(true)[1];
        assert!(((reduced / full).sqrt() - duck).abs() < 0.001);
        tone.present(1., 1., false);
        energy(&mut mixer, 12_000);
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
        let [left, right] = energy(&mut voices, 48000);
        assert!(left > 0.01 && right < 0.0001);
        values[idle.mute_after.unwrap()] = 8.;
        idle.update(&values, 0., -1., 1.);
        energy(&mut voices, 9600);
        assert_eq!(energy(&mut voices, 4800), [0.; 2]);
    }

    #[test]
    fn wav_loop_obeys_range_and_master_volume() {
        let (mut tires, clip, mut values) = load("Defender110", "tire-roll.wav");
        let mut voices = mixer(&tires, clip);
        values[tires.drive] = 20.;
        tires.update(&values, 1e6, 1., 1.);
        assert_eq!(energy(&mut voices, 4800), [0.; 2]);
        tires.update(&values, 1., 1., 0.5);
        let [left, right] = energy(&mut voices, 4800);
        assert!(right > 0.00001 && left < 0.00001);
        tires.update(&values, 1., 1., 0.);
        energy(&mut voices, 9600);
        assert_eq!(energy(&mut voices, 4800), [0.; 2]);
    }
}
