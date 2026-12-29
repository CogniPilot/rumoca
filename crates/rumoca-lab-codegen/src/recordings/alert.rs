//! Format original equipment speech for the built-in audio pack.
use anyhow::{Context, Result, ensure};
use std::{path::Path, process::Command};

const VOICE: &str = concat!(
    "silenceremove=start_periods=1:start_duration=0.017:start_threshold=-45dB:start_silence=0.018,",
    "areverse,",
    "silenceremove=start_periods=1:start_duration=0.04:start_threshold=-50dB:start_silence=0.065,",
    "areverse,",
    "highpass=f=250,",
    "lowpass=f=3900,",
    "equalizer=f=1620:width_type=o:width=1.42:g=3,",
    "acompressor=threshold=0.085:ratio=3.5:attack=2:release=60:makeup=2,",
    "alimiter=limit=0.8:level=false,",
    "apad=pad_dur=0.12",
);

pub(super) fn encode(input: &Path, output: &Path, title: Option<&str>) -> Result<()> {
    let mut command = Command::new("ffmpeg");
    command.args(["-nostdin", "-v", "error"]);
    if title.is_none() {
        command.args(["-f", "f32le", "-ar", "24000", "-ac", "1"]);
    }
    command
        .arg("-i")
        .arg(input)
        .args(["-af", VOICE, "-ar", "24000", "-ac", "1"]);
    if let Some(text) = title {
        command.args(["-metadata", &format!("title={text}")]);
    }
    command.args(["-metadata", "license=Apache-2.0"]);
    if title.is_some() {
        command.args([
            "-metadata",
            "comment=Original Rumoca alert, Kokoro v1.0 af_bella",
        ]);
    }
    let status = command
        .args(["-bitexact", "-c:a", "libopus", "-b:a", "48k", "-y"])
        .arg(output)
        .status()
        .context("encoding alerts requires FFmpeg with libopus")?;
    ensure!(status.success(), "failed to process {}", input.display());
    Ok(())
}
