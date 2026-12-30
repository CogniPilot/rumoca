//! Prepare the two cockpit cuts from the pack's lossless 48 kHz recordings.
use super::{PACK, RATE};
use anyhow::{Result, ensure};
use rumoca_core::{Expression, Literal, VarName};
use rumoca_ir_flat::Model;
use std::{
    f64::consts::{PI, SQRT_2},
    path::Path,
};

// Second-order Butterworth section. Reset the delay line per channel.
fn filter(samples: &mut [f64], hz: f64, high_pass: bool) {
    let g = (PI * hz / RATE as f64).tan();
    let normal = 1. / (1. + SQRT_2 * g + g * g);
    let b = if high_pass { normal } else { normal * g * g };
    let b1 = if high_pass { -2. * b } else { 2. * b };
    let a1 = 2. * (g * g - 1.) * normal;
    let a2 = (1. - SQRT_2 * g + g * g) * normal;
    let (mut d1, mut d2) = (0., 0.);
    for x in samples {
        let y = b * *x + d1;
        d1 = b1 * *x - a1 * y + d2;
        d2 = b * *x - a2 * y;
        *x = y;
    }
}

struct Cut {
    start: u32,
    frames: usize,
    high_pass: f64,
    low_pass: f64,
}

fn edit(flat: &Model, name: &str) -> Result<Cut> {
    let value = |field: &str| {
        let key = format!("{name}.{field}");
        let binding = flat
            .variables
            .get(&VarName::new(&key))
            .and_then(|v| v.binding.as_ref());
        match binding {
            Some(Expression::Literal {
                value: Literal::Real(v),
                ..
            }) => Ok(*v),
            Some(Expression::Literal {
                value: Literal::Integer(n),
                ..
            }) => Ok(*n as f64),
            _ => anyhow::bail!("Expected a literal for CabinMix.{key}"),
        }
    };
    let offset = value("offset")?;
    let duration = value("duration")?;
    let high_pass = value("highPass")?;
    let low_pass = value("lowPass")?;
    let band = 0.0..RATE as f64 / 2.;
    ensure!(
        band.contains(&high_pass) && band.contains(&low_pass),
        "Invalid {name} filter"
    );
    ensure!(offset >= 0. && duration > 0., "Invalid {name} interval");
    Ok(Cut {
        start: (offset * RATE as f64).round() as u32,
        frames: (duration * RATE as f64).round() as usize,
        high_pass,
        low_pass,
    })
}

pub(super) struct Clip {
    pub name: &'static str,
    pub channels: u16,
    pub samples: Vec<f32>,
}

fn read(path: &Path, cut: &Cut) -> Result<(u16, Vec<f32>)> {
    let mut reader = hound::WavReader::open(path)?;
    let spec = reader.spec();
    ensure!(
        matches!(spec.channels, 1 | 2)
            && spec.sample_rate == RATE as u32
            && spec.sample_format == hound::SampleFormat::Int,
        "Expected mono or stereo PCM at {RATE} Hz in {}",
        path.display()
    );
    ensure!(
        cut.frames <= reader.duration().saturating_sub(cut.start) as usize,
        "Short master {}",
        path.display()
    );
    reader.seek(cut.start)?;
    let stride = usize::from(spec.channels);
    let raw: Vec<i32> = reader
        .samples()
        .take(cut.frames * stride)
        .collect::<hound::Result<_>>()?;
    ensure!(raw.len() == cut.frames * stride, "Truncated PCM");
    let scale = 2f64.powi(1 - i32::from(spec.bits_per_sample));
    Ok((
        spec.channels,
        raw.into_iter()
            .map(|x| (f64::from(x) * scale) as f32)
            .collect(),
    ))
}

fn mix(path: &Path, name: &'static str, cut: Cut, dry: &[f32], wet: &[f32]) -> Result<Clip> {
    let (channels, mut samples) = read(&path.join(format!("{name}.wav")), &cut)?;
    let stride = usize::from(channels);
    for lane in 0..stride {
        let mut direct: Vec<f64> = samples[lane..]
            .iter()
            .step_by(stride)
            .copied()
            .map(f64::from)
            .collect();
        if cut.high_pass > 0. {
            filter(&mut direct, cut.high_pass, true);
        }
        let output = samples[lane..].iter_mut().step_by(stride);
        for ((y, &x), &gain) in output.zip(&direct).zip(dry) {
            *y = (x * f64::from(gain)) as f32;
        }
        if cut.low_pass > 0. {
            // A forward and reverse pass preserves the leading edge of the recording.
            filter(&mut direct, cut.low_pass, false);
            direct.reverse();
            filter(&mut direct, cut.low_pass, false);
            let output = samples[lane..].iter_mut().step_by(stride);
            for ((y, x), &gain) in output.zip(direct.into_iter().rev()).zip(wet) {
                *y += (x * f64::from(gain)) as f32;
            }
        }
    }
    Ok(Clip {
        name,
        channels,
        samples,
    })
}

pub(super) fn render(root: &Path) -> Result<[Clip; 2]> {
    let model = super::compile(root, "Entities.F16.CabinMix")?;
    let hit = edit(&model.flat, "hit")?;
    let launch = edit(&model.flat, "launch")?;
    let source = root.join(PACK).join("Entities/F16/Resources/Source");
    let [impact, direct, low] = super::samples(
        &model,
        ["hitGain", "launchGain", "launchLowGain"],
        hit.frames.max(launch.frames),
    )?;
    Ok([
        mix(&source, "cabin-hit", hit, &impact, &[])?,
        mix(&source, "cabin-launch", launch, &direct, &low)?,
    ])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn masters_keep_cockpit_timing_channels_and_level() -> Result<()> {
        let clips = render(&crate::workspace())?;
        for (clip, (name, channels, frames, level)) in clips.into_iter().zip([
            ("cabin-hit", 2, 130_560, 0.1315),
            ("cabin-launch", 1, 42_720, 0.0660),
        ]) {
            assert_eq!(clip.name, name);
            let samples = clip.samples;
            let wav = super::super::wave(clip.channels, &samples)?;
            let reader = hound::WavReader::new(std::io::Cursor::new(wav))?;
            assert_eq!(reader.spec().channels, channels);
            assert_eq!(reader.spec().sample_rate, 48_000);
            assert_eq!(reader.duration(), frames);
            let rms = (samples.iter().map(|x| x * x).sum::<f32>() / samples.len() as f32).sqrt();
            assert!((rms - level).abs() < 0.002, "{name}: {rms}");
            assert!(samples.iter().rev().take(400).all(|x| *x == 0.));
        }
        Ok(())
    }
}
