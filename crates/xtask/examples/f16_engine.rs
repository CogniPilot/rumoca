//! Bake the F-16 engine loop from filtered noise and turbine tones.

use anyhow::{Context, Result, ensure};
use std::f64::consts::{FRAC_PI_2, TAU};
use std::io::Write;
use std::path::Path;
use std::process::{Command, Stdio};

const RATE: usize = 48_000;
const LENGTH: usize = RATE * 6;
const FADE: usize = RATE / 2;

fn engine() -> Vec<f64> {
    let mut seed = 0x16_4a_5e_77_u32;
    let mut low = [0.; 5];
    let gains = [30., 180., 850., 3600., 8400.].map(|hz| 1. - (-TAU * hz / RATE as f64).exp());
    let mut samples = Vec::with_capacity(LENGTH + FADE);
    for n in 0..LENGTH + FADE {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let noise = f64::from(seed as i32) / f64::from(i32::MAX);
        for (stage, gain) in low.iter_mut().zip(gains) {
            *stage += gain * (noise - *stage);
        }
        let [sub, bass, mid, high, hiss] = low;
        let t = n as f64 / RATE as f64;
        let phase = TAU * 162. * t + 0.65 * (TAU * 1.6 * t).sin();
        let compressor = 0.023 * (phase * 9.7).sin() + 0.011 * (phase * 20.4).sin();
        let roar = 2.3 * (bass - sub) + 0.7 * (mid - bass) + 0.21 * (high - mid);
        let jet = (0.18 + 0.8 * bass.abs()) * (hiss - high);
        samples.push((roar + jet + compressor + 0.04 * phase.sin()).tanh());
    }
    for i in 0..FADE {
        let (fade_in, fade_out) = (FRAC_PI_2 * i as f64 / FADE as f64).sin_cos();
        samples[i] = samples[i] * fade_in + samples[LENGTH + i] * fade_out;
    }
    samples.truncate(LENGTH);
    samples
}

fn main() -> Result<()> {
    let output = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../modelica/packs/RumPakStd/Entities/F16/Resources/Audio/engine-loop.opus");
    let samples = engine();
    let rms = (samples.iter().map(|s| s * s).sum::<f64>() / LENGTH as f64).sqrt();
    let pcm: Vec<_> = samples
        .iter()
        .flat_map(|s| ((s * 0.08 / rms) as f32).to_le_bytes())
        .collect();
    let mut encoder = Command::new("ffmpeg")
        .args([
            "-v",
            "error",
            "-f",
            "f32le",
            "-ar",
            &RATE.to_string(),
            "-ac",
            "1",
            "-i",
            "-",
        ])
        .args(["-bitexact", "-c:a", "libopus", "-b:a", "80k", "-y"])
        .arg(output)
        .stdin(Stdio::piped())
        .spawn()
        .context("encoding the engine loop requires FFmpeg with libopus")?;
    encoder
        .stdin
        .take()
        .context("missing encoder input")?
        .write_all(&pcm)?;
    ensure!(
        encoder.wait()?.success(),
        "failed to encode the engine loop"
    );
    Ok(())
}
