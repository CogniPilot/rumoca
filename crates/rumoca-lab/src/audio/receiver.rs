//! Offline adapter for the same Modelica filter used during live speech.
use std::{
    env, fs,
    io::{self, Write},
};

macro_rules! audio_kernel {
    ($name:ident) => {
        #[allow(dead_code, non_snake_case, unused_variables)]
        mod $name {
            include!(concat!(env!("OUT_DIR"), "/", stringify!($name), ".rs"));
        }
    };
}

mod radio;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut args = env::args_os().skip(1);
    let index = args.next().ok_or("Missing cue file")?;
    let mut ticks = 0;
    let mut cues = vec![0];
    let mut seed: u32 = args
        .next()
        .ok_or("Missing seed")?
        .to_string_lossy()
        .parse()?;
    let mut out = io::BufWriter::new(io::stdout().lock());
    while let Some(style) = args.next() {
        let bytes = fs::read(args.next().ok_or("Missing voice")?)?;
        let (words, remainder) = bytes.as_chunks::<4>();
        if words.is_empty() || !remainder.is_empty() {
            return Err("Malformed PCM voice".into());
        }
        let input = words
            .iter()
            .map(|s| f32::from_le_bytes(*s))
            .collect::<Vec<_>>();
        let samples = radio::samples(&input, style == "cheer", seed)?;
        // The Modelica handset pads each 24 kHz take to a 10 ms boundary.
        if !samples.len().is_multiple_of(240) {
            return Err("Handset interval ends between ticks".into());
        }
        ticks += samples.len() / 240;
        cues.push(ticks);
        for sample in samples {
            out.write_all(&sample.to_le_bytes())?;
        }
        seed += 1;
    }
    out.flush()?;
    fs::write(index, format!("{cues:?}"))?;
    Ok(())
}
