use super::{
    ClipPath, Emitter, Mode,
    clip::{Clip, Result},
    cues,
    mixer::{Settings, Signal, Voice},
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
                attack: 0.,
                bandpass: 0.,
                cabin_cutoff: 0.,
            },
        }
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
    mut voices: Vec<Voice>,
    mut music: playback::Bus,
) -> Result<Stream> {
    let channels = usize::from(config.channels);
    let rate = config.sample_rate;
    let failed = music.disconnect_handler();
    let output = device.build_output_stream(
        config,
        move |samples: &mut [T], _| {
            music.begin();
            render(samples, channels, &mut voices, Some(&mut music));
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
    voices: &mut [Voice],
    mut music: Option<&mut playback::Bus>,
) {
    for voice in &mut *voices {
        voice.begin();
    }
    for frame in samples.chunks_exact_mut(channels) {
        let mut stereo = [0.; 2];
        if let Some(bus) = &mut music {
            bus.mix(&mut stereo);
        }
        for voice in &mut *voices {
            voice.mix(&mut stereo);
        }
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

    fn mixer(channel: &Channel, clip: Clip) -> Vec<Voice> {
        vec![Voice::new(
            clip,
            channel.source.into(),
            channel.control.clone(),
            48_000,
        )]
    }

    fn energy(voices: &mut [Voice], frames: usize) -> [f32; 2] {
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
        let mut voices = vec![Voice::new(clip, track.settings, track.signal.clone(), rate)];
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
