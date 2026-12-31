//! Native execution and paired throughput samples for the elementary benchmark.
use super::{Inputs, Operation};
use serde::{Deserialize, Serialize};
use std::hint::black_box;
use std::io::{self, Write};
use std::time::Instant;

#[derive(Serialize)]
pub(super) struct Info {
    pub(super) name: &'static str,
    pub(super) variant: &'static str,
    pub(super) width: usize,
    pub(super) arity: usize,
    #[serde(skip)]
    pub(super) measure: fn(&[Inputs], u32, bool) -> f64,
}

#[derive(Deserialize)]
struct Batch {
    check: Vec<Inputs>,
    timed: Vec<Inputs>,
}

#[derive(Deserialize)]
struct Plan {
    rounds: u32,
    repeats: u32,
    batches: Vec<Batch>,
}

#[derive(Serialize)]
struct ResultRow {
    values: Vec<u64>,
    ns: Vec<f64>,
    host_ns: Vec<f64>,
}

#[inline(never)]
pub(super) fn time<T>(inputs: &[Inputs], repeats: u32, function: impl Fn(Inputs) -> T) -> f64 {
    let start = Instant::now();
    for _ in 0..repeats {
        for &input in black_box(inputs) {
            black_box(function(input));
        }
    }
    start.elapsed().as_secs_f64() * 1.0e9 / (inputs.len() as f64 * f64::from(repeats))
}

fn measure(op: &Operation, batch: &Batch, rounds: u32, repeats: u32) -> ResultRow {
    let values = batch.check.iter().copied().map(op.evaluate).collect();
    let sample = |host| (op.info.measure)(&batch.timed, repeats, host);
    let mut ns = Vec::new();
    let mut host_ns = Vec::new();
    sample(false);
    sample(true);
    for round in 0..rounds {
        if round % 2 == 0 {
            ns.push(sample(false));
            host_ns.push(sample(true));
        } else {
            host_ns.push(sample(true));
            ns.push(sample(false));
        }
    }
    ResultRow {
        values,
        ns,
        host_ns,
    }
}

pub(super) fn run(operations: &[Operation]) -> Result<(), Box<dyn std::error::Error>> {
    let mut writer = io::BufWriter::new(io::stdout().lock());
    if std::env::args().nth(1).as_deref() == Some("--catalogue") {
        let info = operations.iter().map(|op| &op.info).collect::<Vec<_>>();
        serde_json::to_writer(&mut writer, &info)?;
    } else {
        let plan: Plan = serde_json::from_reader(io::stdin().lock())?;
        if plan.batches.len() != operations.len()
            || plan.rounds == 0
            || plan.repeats == 0
            || plan
                .batches
                .iter()
                .any(|b| b.check.is_empty() || b.timed.is_empty())
        {
            return Err("expected nonempty checks and timing inputs for every operation".into());
        }
        let reports = operations
            .iter()
            .zip(&plan.batches)
            .map(|(op, batch)| measure(op, batch, plan.rounds, plan.repeats))
            .collect::<Vec<_>>();
        serde_json::to_writer(&mut writer, &reports)?;
    }
    writer.flush()?;
    Ok(())
}
