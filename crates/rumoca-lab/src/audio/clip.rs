use ogg::reading::PacketReader;
use opus::{Channels, Decoder};
use std::{error::Error, fs::File, io::BufReader, path::Path, sync::Arc};

pub(super) type Result<T> = std::result::Result<T, Box<dyn Error>>;

#[derive(Clone)]
pub(super) struct Clip {
    pub samples: Arc<[f32]>,
    pub rate: u32,
}

impl Clip {
    pub fn load(path: &Path) -> Result<Self> {
        let (rate, samples) = match path.extension().and_then(|ext| ext.to_str()) {
            Some("opus") => (48_000, opus(path)?),
            Some("wav") => wave(path)?,
            _ => return Err("Expected an Opus or WAV sound asset".into()),
        };
        if rate == 0 || samples.is_empty() || samples.iter().any(|v| !v.is_finite()) {
            return Err("Invalid PCM data".into());
        }
        Ok(Self {
            rate,
            samples: samples.into(),
        })
    }
}

trait AudioInput: std::io::Read + std::io::Seek + Send {}
impl<T: std::io::Read + std::io::Seek + Send> AudioInput for T {}

fn source(path: &Path) -> Result<Box<dyn AudioInput>> {
    // An installed pack can replace a synthesized shared effect with a recording.
    if let Some(bytes) = super::embedded_clip(path)
        && !(path
            .ancestors()
            .any(|p| p.ends_with("Resources/Audio/Effects"))
            && path.is_file())
    {
        return Ok(Box::new(std::io::Cursor::new(bytes)));
    }
    Ok(Box::new(BufReader::new(File::open(path)?)))
}

/// Decode one packet at a time. Effects collapse to mono at load time, while
/// a playing station consumes the original stereo channels incrementally.
pub(super) struct OpusStream {
    reader: PacketReader<Box<dyn AudioInput>>,
    decoder: Decoder,
    frame: Vec<f32>,
    pub channels: usize,
    scale: f32,
    skip: usize,
    position: usize,
    page_offset: usize,
    ended: bool,
}

impl OpusStream {
    pub fn open(path: &Path) -> Result<Self> {
        let mut reader = PacketReader::new(source(path)?);
        let header = reader.read_packet_expected()?.data;
        if !header.starts_with(b"OpusHead") || header.len() < 19 || header[18] != 0 {
            return Err("Expected a mono or stereo Opus stream".into());
        }
        let layout = match header[9] {
            1 => Channels::Mono,
            2 => Channels::Stereo,
            _ => return Err("Unsupported Opus channel count".into()),
        };
        let channels = usize::from(header[9]);
        let skip = usize::from(u16::from_le_bytes([header[10], header[11]]));
        let gain_db = i16::from_le_bytes([header[16], header[17]]) as f32 / 256.;
        if !reader.read_packet_expected()?.data.starts_with(b"OpusTags") {
            return Err("Missing Opus tags".into());
        }
        Ok(Self {
            reader,
            decoder: Decoder::new(48_000, layout)?,
            frame: vec![0.; 5760 * channels],
            channels,
            scale: 10f32.powf(gain_db / 20.),
            skip,
            position: 0,
            page_offset: 0,
            ended: false,
        })
    }

    /// A single logical Ogg stream ends in a page of at most 65,307 bytes.
    /// Read its granule without changing the streaming decoder's cursor.
    pub fn duration(&self, path: &Path) -> Result<f32> {
        let mut file = source(path)?;
        let offset = file
            .seek(std::io::SeekFrom::End(0))?
            .saturating_sub(2 * 65_307);
        let mut reader = PacketReader::new(file);
        reader.seek_bytes(std::io::SeekFrom::Start(offset))?;
        while let Some(packet) = reader.read_packet()? {
            if packet.last_in_stream() {
                let frames = packet
                    .absgp_page()
                    .checked_sub(self.skip as u64)
                    .ok_or("Invalid Opus duration")?;
                return Ok(frames as f32 / 48_000.);
            }
        }
        Err("Missing Opus end page".into())
    }

    pub fn next(&mut self) -> Result<Option<&[f32]>> {
        if self.ended {
            return Ok(None);
        }
        let packet = self.reader.read_packet_expected()?;
        let count = self
            .decoder
            .decode_float(&packet.data, &mut self.frame, false)?;
        let begin = self.skip.saturating_sub(self.position).min(count);
        self.ended = packet.last_in_stream();
        let end = if self.ended {
            let last: usize = packet.absgp_page().try_into()?;
            last.checked_sub(self.page_offset)
                .and_then(|n| n.checked_sub(self.position))
                .filter(|n| *n <= count && *n >= begin)
                .ok_or("Invalid final Opus granule")?
        } else {
            count
        };
        self.position += count;
        // A page timestamp can jump ahead of the decoded PCM. Anchor the final
        // trim to the preceding page while counting pre-skip in decoded samples.
        if packet.last_in_page() && !self.ended {
            let last: usize = packet.absgp_page().try_into()?;
            self.page_offset = last
                .checked_sub(self.position)
                .ok_or("Invalid Opus page granule")?;
        }
        let frame = &mut self.frame[begin * self.channels..end * self.channels];
        for sample in frame.iter_mut() {
            *sample *= self.scale;
        }
        Ok(Some(frame))
    }
}

fn opus(path: &Path) -> Result<Vec<f32>> {
    let mut stream = OpusStream::open(path)?;
    let channels = stream.channels;
    let mut samples = Vec::new();
    while let Some(frame) = stream.next()? {
        samples.extend(
            frame
                .chunks_exact(channels)
                .map(|s| s.iter().sum::<f32>() / channels as f32),
        );
    }
    Ok(samples)
}

fn wave(path: &Path) -> Result<(u32, Vec<f32>)> {
    let input = source(path)?;
    let mut reader = hound::WavReader::new(input)?;
    let format = reader.spec();
    let mut samples: Vec<f32> = match format.sample_format {
        hound::SampleFormat::Float => reader.samples().collect::<hound::Result<_>>()?,
        hound::SampleFormat::Int => {
            let scale = 2f32.powi(1 - i32::from(format.bits_per_sample));
            reader
                .samples::<i32>()
                .map(|v| v.map(|x| x as f32 * scale))
                .collect::<hound::Result<_>>()?
        }
    };
    let channels = usize::from(format.channels);
    if channels > 1 {
        for i in 0..samples.len() / channels {
            samples[i] = samples[i * channels..(i + 1) * channels]
                .iter()
                .sum::<f32>()
                / channels as f32;
        }
        samples.truncate(samples.len() / channels);
    }
    Ok((format.sample_rate, samples))
}

#[test]
fn tower_calls_trim_the_last_packet_after_page_timestamp_gaps() {
    let directory = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../modelica/packs/RumPakStd/Worlds/PurdueAirport/Resources/Audio");
    // Decoded mono samples at 48 kHz, checked against FFmpeg.
    for (name, length) in [
        ("tower-approach.opus", 611_040),
        ("tower-approach-sarah.opus", 620_640),
        ("tower-go-around.opus", 425_040),
        ("tower-go-around-sarah.opus", 432_240),
        ("tower-landing.opus", 529_440),
        ("tower-landing-sarah.opus", 531_840),
        ("tower-takeoff.opus", 583_440),
        ("tower-takeoff-sarah.opus", 589_440),
    ] {
        let clip = Clip::load(&directory.join(name)).unwrap();
        assert_eq!(clip.samples.len(), length, "{name}");
    }
}

#[test]
fn mounted_rotor_recording_overrides_the_synthesized_fallback() -> Result<()> {
    let root = std::env::temp_dir().join(format!("rumoca-rotor-{}", std::process::id()));
    let path = root.join("RumPakStd/Resources/Audio/Effects/multirotor.opus");
    let fallback = Clip::load(&path)?;
    let recording = super::embedded_clip(&path.with_file_name("gear-lock.opus")).unwrap();
    std::fs::create_dir(&root)?;
    std::fs::create_dir_all(path.parent().unwrap())?;
    std::fs::write(&path, recording)?;
    let installed = Clip::load(&path);
    std::fs::remove_dir_all(root)?;
    assert_ne!(installed?.samples.len(), fallback.samples.len());
    assert_eq!(Clip::load(&path)?.samples, fallback.samples);
    Ok(())
}

#[test]
fn native_player_can_open_source_only_packs() {
    let root = Path::new("unmounted/RumPakStd");
    for (name, length) in [
        ("Entities/F16/Resources/Audio/engine-idle.opus", 336_000),
        ("Entities/F16/Resources/Audio/engine-start.opus", 840_000),
        ("Entities/F16/Resources/Audio/cabin-hit.opus", 130_560),
        ("Entities/F16/Resources/Audio/cabin-launch.opus", 42_720),
        ("Entities/F16/Resources/Audio/tracking.opus", 48_000),
        ("Entities/F16/Resources/Audio/lock.opus", 48_000),
        ("Entities/F16/Resources/Audio/incoming.opus", 48_000),
        ("Entities/F16/Resources/Audio/chaff.opus", 48_000),
        ("Entities/F16/Resources/Audio/flares.opus", 48_000),
        ("Resources/Audio/Effects/gear-pump.opus", 144_000),
        ("Resources/Audio/Effects/gear-lock.opus", 33_600),
        ("Resources/Audio/Effects/impact.opus", 129_600),
        ("Resources/Audio/Effects/multirotor.opus", 48_000),
    ] {
        let clip = Clip::load(&root.join(name)).expect("built-in sound");
        assert_eq!(clip.rate, 48_000);
        assert_eq!(clip.samples.len(), length);
        assert!(clip.samples.iter().any(|sample| sample.abs() > 0.01));
    }
    for name in [
        "Entities/F16/Resources/Audio/com2-af-bella.opus",
        "Entities/F16/Resources/Audio/alert-flare.opus",
        "Resources/Audio/Effects/alert-gear.opus",
    ] {
        let path = root.join(name);
        let clip = Clip::load(&path).unwrap();
        assert!(clip.samples.iter().any(|x| x.abs() > 0.01));
        let stream = OpusStream::open(&path).unwrap();
        assert!(
            (stream.duration(&path).unwrap() - clip.samples.len() as f32 / 48_000.).abs() < 0.001
        );
    }
    assert!(Clip::load(Path::new("other-pack/Resources/Audio/Effects/impact.opus")).is_err());
}
