//! Build pack effects for the desktop player, static library and release archives.
mod cabin;
#[cfg(feature = "recordings")]
mod codec;
mod gear;
mod impact;

use crate::{Host, Outputs};
use anyhow::{Context, Result, ensure};
use rumoca_compile::{Session, compile::CompilationResult};
use rumoca_solver::SolveRuntime;
#[cfg(feature = "recordings")]
use std::fmt::Write;
use std::fs;

const RATE: usize = 48_000;
const PACK: &str = "modelica/packs/RumPakStd";
const EFFECTS: &str = "Resources/Audio/Effects";
const AIRCRAFT: &str = "Entities/F16/Resources/Audio";
const CUES: [&str; 5] = ["tracking", "lock", "incoming", "chaff", "flares"];
const MOTION: [(&str, &str); 7] = [
    ("shoe", "shoe-step"),
    ("sole", "robot-step"),
    ("rotor", "multirotor"),
    ("propeller", "propeller"),
    ("servo", "servo"),
    ("turbulence", "swim-flow"),
    ("thruster", "thruster"),
];

fn compile(root: &std::path::Path, name: &str) -> Result<CompilationResult> {
    let path = root
        .join(PACK)
        .join(format!("{}.mo", name.replace('.', "/")));
    let mut session = Session::default();
    session.add_document(&path.to_string_lossy(), &fs::read_to_string(&path)?)?;
    let (result, _) = session
        .compile_model_strict_once(&format!("RumPakStd.{name}"))
        .map_err(|report| anyhow::anyhow!("{name} failed with {}", report.failure_summary(6)))?
        .into_parts();
    Ok(result)
}

// Read every output of one Modelica solve at the same sample instant.
fn samples<const N: usize>(
    result: &CompilationResult,
    signals: [&str; N],
    frames: usize,
) -> Result<[Vec<f32>; N]> {
    let model = rumoca_sim::lower_dae_for_simulation(&result.dae, &Default::default())?;
    let runtime = SolveRuntime::new(&model)?;
    let mut indices = [0; N];
    for (slot, name) in indices.iter_mut().zip(signals) {
        *slot = model
            .problem
            .solver_index(name)
            .with_context(|| format!("missing sound output {name}"))?;
    }
    let mut channels = signals.map(|_| Vec::with_capacity(frames));
    let mut values = Vec::new();
    let params = model.parameters.to_vec();
    for frame in 0..frames {
        let t = frame as f64 / RATE as f64;
        runtime.full_solver_y_into(t, &[], &params, 1e-9, 64, &mut values)?;
        for (channel, slot) in channels.iter_mut().zip(indices) {
            channel.push(values[slot] as f32);
        }
    }
    Ok(channels)
}

fn normalize(samples: &mut [f32]) {
    let rms = (samples.iter().map(|x| x * x).sum::<f32>() / samples.len() as f32).sqrt();
    let peak = samples.iter().fold(0f32, |v, x| v.max(x.abs()));
    let gain = (0.145 / rms).min(0.88 / peak);
    for x in samples {
        *x *= gain;
    }
}

pub(super) fn render(outputs: &Outputs) -> Result<()> {
    let mut registry = String::from("&[\n");
    let mut effects = Vec::new();
    let mut emit = |folder: &str, name: &str, channels: u16, samples: &[f32]| -> Result<()> {
        let file = format!("{PACK}/{folder}/{name}");
        ensure!(samples.iter().any(|x| x.abs() > 0.0), "silent effect");
        ensure!(
            samples.iter().all(|x| x.abs() <= 1.),
            "invalid effect samples"
        );
        ensure!(
            matches!(channels, 1 | 2) && samples.len().is_multiple_of(usize::from(channels)),
            "invalid effect channels"
        );
        effects.push(format!("{folder}/{name}.opus"));
        if let Some(index) = &outputs.tracked {
            ensure!(
                !index.contains(&format!("{file}.wav")),
                "obsolete generated sound {file}.wav is tracked"
            );
        }
        #[cfg(feature = "recordings")]
        {
            outputs.write(&format!("{file}.opus"), codec::encode(channels, samples)?)?;
            writeln!(
                registry,
                r#"("RumPakStd/{folder}/{name}.opus", include_bytes!(concat!(env!("OUT_DIR"), "/{file}.opus"))),"#
            )?;
        }
        Ok(())
    };
    for clip in cabin::render(&outputs.root)? {
        emit(AIRCRAFT, clip.name, clip.channels, &clip.samples)?;
    }
    let cues = samples(
        &compile(&outputs.root, "Entities.F16.CueSample")?,
        CUES,
        RATE,
    )?;
    for (name, samples) in CUES.into_iter().zip(cues) {
        emit(AIRCRAFT, name, 1, &samples)?;
    }
    let motion = samples(
        &compile(&outputs.root, "MotionSample")?,
        MOTION.map(|(signal, _)| signal),
        RATE,
    )?;
    for ((signal, name), mut samples) in MOTION.into_iter().zip(motion) {
        // One-shot voices must finish before the next contact. Leave the
        // full integral period of every repeating sound untouched.
        if matches!(signal, "shoe" | "sole")
            && let Some(end) = samples.iter().rposition(|&s| s != 0.)
        {
            samples.truncate(end + 2);
        }
        normalize(&mut samples);
        emit(EFFECTS, name, 1, &samples)?;
    }
    for (name, mut samples) in [
        ("gear-pump", gear::hydraulic_pump()),
        ("gear-lock", gear::lock()),
        ("impact", impact::render()),
    ] {
        normalize(&mut samples);
        emit(EFFECTS, name, 1, &samples)?;
    }
    if outputs.includes(Host::View) {
        outputs.write(
            "crates/rumoca-lab/src/audio/generated/effect_paths.rs",
            format!("&{effects:?}"),
        )?;
        registry.push_str("]\n");
        outputs.write("crates/rumoca-lab/src/audio/generated.rs", registry)?;
    }
    Ok(())
}
