//! Time a recorded series of commands without rendering, IPC or JSON in the loop.
//! cargo run -p rumoca --profile msl-fast --example session_replay -- image.rumsim trace.json
//! trace.json is { "dt":0.1, "inputs":["u"], "outputs":["x"], "rows":[[1],[2]] }.

use anyhow::{Context, Result, ensure};
use rumoca_sim::SimulationSession;
use serde::Deserialize;
use std::{
    env, fs,
    hint::black_box,
    num::NonZeroUsize,
    time::{Duration, Instant},
};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Trace {
    dt: f64,
    inputs: Vec<String>,
    outputs: Vec<String>,
    rows: Vec<Vec<f64>>,
    #[serde(default)]
    extra_reads: Vec<ReadGroup>,
}

/// Separate requests model consumers with different observation rates.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReadGroup {
    every: NonZeroUsize,
    outputs: Vec<String>,
}

fn read(session: &SimulationSession, names: &[String], checksum: &mut f64) -> Result<()> {
    for (name, sample) in names.iter().zip(session.selected_values(names)?) {
        let value = sample.with_context(|| format!("missing output {name}"))?;
        ensure!(value.is_finite(), "non-finite {name} at {}", session.time());
        *checksum += black_box(value);
    }
    Ok(())
}

impl Trace {
    fn run(&self, session: &mut SimulationSession) -> Result<()> {
        ensure!(
            self.dt > 0. && self.dt.is_finite() && !self.rows.is_empty(),
            "empty trace or invalid dt"
        );
        let mut frame: Vec<_> = self.inputs.iter().map(|n| (n.as_str(), 0.)).collect();
        let initial = session.time();
        let mut checksum = 0.;
        let started = Instant::now();
        let mut reads = Duration::ZERO;
        for (index, row) in self.rows.iter().enumerate() {
            ensure!(row.len() == frame.len(), "wrong number of inputs");
            for ((_, value), x) in frame.iter_mut().zip(row) {
                *value = *x;
            }
            session.set_inputs(&frame)?;
            session.step(self.dt)?;
            let now = Instant::now();
            read(session, &self.outputs, &mut checksum)?;
            for group in self
                .extra_reads
                .iter()
                .filter(|group| index % group.every == 0)
            {
                read(session, &group.outputs, &mut checksum)?;
            }
            reads += now.elapsed();
        }
        let elapsed = started.elapsed().as_secs_f64();
        let simulated = session.time() - initial;
        ensure!(
            (simulated - self.rows.len() as f64 * self.dt).abs() <= 1e-7 * simulated,
            "incomplete replay"
        );
        if !self.extra_reads.is_empty() {
            println!(
                "Readback with {} additional groups took {:.6}s",
                self.extra_reads.len(),
                reads.as_secs_f64()
            );
        }
        println!(
            "{} frames with {} inputs and {} outputs in {elapsed:.6}s for {simulated:.6}s ({:.2}x) sum={checksum:.10e}",
            self.rows.len(),
            self.inputs.len(),
            self.outputs.len(),
            simulated / elapsed
        );
        Ok(())
    }
}

fn main() -> Result<()> {
    let mut args = env::args_os().skip(1);
    let bytes = fs::read(args.next().context("expected .rumsim")?)?;
    let trace: Trace =
        serde_json::from_slice(&fs::read(args.next().context("expected trace.json")?)?)?;
    let repeats: usize = args
        .next()
        .map(|s| s.to_string_lossy().parse())
        .transpose()?
        .unwrap_or(1);
    ensure!(repeats > 0, "expected a positive repeat count");
    let started = Instant::now();
    let mut session = SimulationSession::from_image(&bytes)?;
    println!("session opened in {:.3}s", started.elapsed().as_secs_f64());
    for i in 0..repeats {
        if i > 0 {
            session.reset(0.)?;
        }
        trace.run(&mut session)?;
    }
    Ok(())
}
