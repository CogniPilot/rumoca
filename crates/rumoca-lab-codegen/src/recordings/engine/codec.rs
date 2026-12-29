use anyhow::{Context, Result, ensure};
use std::{
    io::Write,
    path::Path,
    process::{Command, Stdio},
};

pub(super) fn encode(samples: &[f32], output: &Path, metadata: &[&str]) -> Result<()> {
    let rms = (samples.iter().map(|x| x * x).sum::<f32>() / samples.len() as f32).sqrt();
    let peak = samples.iter().fold(0f32, |v, x| v.max(x.abs()));
    ensure!(rms > 0.0, "empty sound");
    let gain = (0.145 / rms).min(0.88 / peak);
    let pcm: Vec<_> = samples
        .iter()
        .flat_map(|x| (x * gain).to_le_bytes())
        .collect();
    let mut command = Command::new("ffmpeg");
    command.args([
        "-v", "error", "-f", "f32le", "-ar", "48000", "-ac", "1", "-i", "-",
    ]);
    for field in metadata {
        command.args(["-metadata", field]);
    }
    let mut encoder = command
        .args(["-bitexact", "-c:a", "libopus", "-b:a", "96k", "-y"])
        .arg(output)
        .stdin(Stdio::piped())
        .spawn()
        .context("encoding requires FFmpeg with libopus")?;
    encoder
        .stdin
        .take()
        .context("missing encoder input")?
        .write_all(&pcm)?;
    ensure!(
        encoder.wait()?.success(),
        "failed to encode {}",
        output.display()
    );
    Ok(())
}
