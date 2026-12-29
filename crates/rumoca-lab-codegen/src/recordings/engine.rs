//! Build the F-16 startup and sound loops from local CC0 field recordings.
mod codec;

use anyhow::{Context, Result, ensure};
use sha2::{Digest, Sha256};
use std::f32::consts::FRAC_PI_2;
use std::path::{Path, PathBuf};
use std::process::Command;

const RATE: usize = 48_000;
const FADE: usize = RATE / 2;
const LICENSE: &str = "license=https://creativecommons.org/publicdomain/zero/1.0/";

fn recording(dir: &Path, file: &str, sha256: &str) -> Result<PathBuf> {
    let path = dir.join(file);
    let number = file.get(..3).context("invalid sound id")?;
    if verify(&path, sha256).is_err() {
        let tmp = tempfile::NamedTempFile::new_in(dir)?;
        let status = Command::new("curl")
            .args([
                "--fail",
                "--silent",
                "--show-error",
                "--retry",
                "3",
                "--max-time",
                "120",
            ])
            .arg(format!(
                "https://cdn.freesound.org/previews/{number}/{file}"
            ))
            .arg("--output")
            .arg(tmp.path())
            .status()
            .context("fetching field recordings requires curl")?;
        ensure!(status.success(), "failed to fetch {file}");
        verify(tmp.path(), sha256)?;
        tmp.persist(&path)?;
    }
    Ok(path)
}

fn verify(path: &Path, sha256: &str) -> Result<()> {
    let mut digest = Sha256::new();
    std::io::copy(&mut std::fs::File::open(path)?, &mut digest)?;
    ensure!(
        format!("{:x}", digest.finalize()) == sha256,
        "unexpected recording {}",
        path.display()
    );
    Ok(())
}

fn decode(source: &Path, start: &str, duration: &str, filter: &str) -> Result<Vec<f32>> {
    let decoded = Command::new("ffmpeg")
        .args(["-v", "error", "-ss", start, "-i"])
        .arg(source)
        .args([
            "-t", duration, "-vn", "-ac", "1", "-ar", "48000", "-af", filter, "-f", "f32le", "-",
        ])
        .output()
        .context("decoding the source requires FFmpeg")?;
    ensure!(
        decoded.status.success(),
        "{}",
        String::from_utf8_lossy(&decoded.stderr)
    );
    let pcm: Vec<f32> = decoded
        .stdout
        .as_chunks::<4>()
        .0
        .iter()
        .map(|v| f32::from_le_bytes(*v))
        .collect();
    ensure!(pcm.len() >= RATE, "short source segment");
    Ok(pcm)
}

fn extract(source: &Path, start: &str, duration: &str, filter: &str) -> Result<Vec<f32>> {
    let mut pcm = decode(source, start, duration, filter)?;
    // Keep the fly-by's changing distance out of the throttle envelope.
    let gains: Vec<_> = pcm
        .chunks(RATE / 4)
        .map(|block| {
            let power = block.iter().map(|x| x * x).sum::<f32>() / block.len() as f32;
            0.14 / power.max(1e-6).sqrt()
        })
        .collect();
    for (i, x) in pcm.iter_mut().enumerate() {
        let pos = (i as f32 / (RATE / 4) as f32 - 0.5).max(0.0);
        let j = pos.floor() as usize;
        let a = gains[j];
        let b = gains.get(j + 1).copied().unwrap_or(a);
        *x *= a + pos.fract() * (b - a);
    }
    Ok(pcm)
}

fn blend(first: &mut [f32], last: &[f32]) {
    for (i, x) in first.iter_mut().take(FADE).enumerate() {
        let (a, b) = (FRAC_PI_2 * i as f32 / FADE as f32).sin_cos();
        *x = a * *x + b * last[i];
    }
}

fn looped(mut samples: Vec<f32>) -> Result<Vec<f32>> {
    ensure!(
        samples.len() == 7 * RATE + FADE,
        "unexpected segment length"
    );
    let tail = samples.split_off(7 * RATE);
    blend(&mut samples, &tail);
    Ok(samples)
}

fn afterburner(path: &Path) -> Result<Vec<f32>> {
    let eq = "highpass=f=28,bass=g=10:f=250,treble=g=-4:f=4100,lowpass=f=12000";
    let mut first = extract(path, "12.8", "4", eq)?;
    let mut second = extract(path, "39", "4", eq)?;
    let tail = first.split_off(first.len() - FADE);
    blend(&mut second, &tail);
    first.extend(second);
    looped(first)
}

pub(super) fn build(root: &Path, dir: &Path) -> Result<()> {
    let idle = recording(
        root,
        "322178_754558-hq.mp3",
        "5d0ba14275449ac1707aa352df14e53517dc80e83bcf5904aa57867b5c64d8a8",
    )?;
    let taxi = recording(
        root,
        "276295_1402315-hq.mp3",
        "7cd2a34b6542b3039d4a34f10aa2150e1fa4c9218f361d07ad69fcc9b5b09886",
    )?;
    let takeoff = recording(
        root,
        "275990_1402315-hq.mp3",
        "8f477bc737c299906e61ea92d0c6dddba724adb6a5d3cd6108516e1ecadb7248",
    )?;
    let pair = recording(
        root,
        "276296_1402315-hq.mp3",
        "ee1af4593bdb7e9826f9aa6dc2e0a43676c68ab343c6cbc82854d15759797641",
    )?;
    // Retain the ignition transient and rising compressor harmonics. Only
    // steady loops use the quarter-second level matching in extract().
    let start = decode(
        &idle,
        "0",
        "17.5",
        "highpass=f=32,bass=g=2:f=250,treble=g=-3:f=4800,lowpass=f=8500,afade=t=in:d=0.05,afade=t=out:st=14:d=3.5:curve=qsin",
    )?;
    codec::encode(
        &start,
        &dir.join("engine-start.opus"),
        &[
            "artist=ikbenraar",
            "source=https://freesound.org/people/ikbenraar/sounds/322178/",
            LICENSE,
        ],
    )?;
    let turbine = looped(extract(
        &idle,
        "18",
        "7.5",
        "highpass=f=32,bass=g=5:f=280,treble=g=-5:f=4200,lowpass=f=7000",
    )?)?;
    let mut dry = looped(extract(
        &takeoff,
        "22",
        "7.5",
        "highpass=f=29,bass=g=3:f=180",
    )?)?;
    let taxi = looped(extract(
        &taxi,
        "2",
        "7.5",
        "highpass=f=130,lowpass=f=10000",
    )?)?;
    for (sample, passing) in dry.iter_mut().zip(taxi) {
        *sample += passing * 0.58;
    }
    codec::encode(
        &turbine,
        &dir.join("engine-idle.opus"),
        &[
            "artist=ikbenraar",
            "source=https://freesound.org/people/ikbenraar/sounds/322178/",
            LICENSE,
        ],
    )?;
    codec::encode(
        &dry,
        &dir.join("engine-dry.opus"),
        &[
            "artist=Sandermotions",
            "source=https://freesound.org/people/Sandermotions/sounds/275990/ + 276295",
            LICENSE,
        ],
    )?;
    codec::encode(
        &afterburner(&pair)?,
        &dir.join("engine-burner.opus"),
        &[
            "artist=Sandermotions",
            "source=https://freesound.org/people/Sandermotions/sounds/276296/",
            LICENSE,
        ],
    )
}
