//! Hardware benchmarks run opt-in external executors. Each process owns its
//! warmup, synchronization, and capture of the requested primal and pullback.
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    process::{Command, Stdio},
};

#[derive(Deserialize)]
struct Runner {
    args: Vec<String>,
    #[serde(default)]
    env: BTreeMap<String, String>,
    timing_file: PathBuf,
    samples_pointer: String,
}
#[derive(Deserialize)]
struct Output {
    file: PathBuf,
    oracle: PathBuf,
    max_relative_l2: f64,
}
#[derive(Deserialize)]
struct Experiment {
    candidate: Runner,
    references: BTreeMap<String, Runner>,
    outputs: Vec<Output>,
    fixture: PathBuf,
    samples: usize,
}

fn median(mut values: Vec<f64>) -> f64 {
    values.sort_by(f64::total_cmp);
    let n = values.len();
    (values[(n - 1) / 2] + values[n / 2]) * 0.5
}

fn agreement(actual: &Path, expected: &[u8]) -> Result<f64> {
    let data = fs::read(actual).with_context(|| actual.display().to_string())?;
    ensure!(
        !data.is_empty() && data.len() == expected.len() && data.len().is_multiple_of(4),
        "FP32 output size differs"
    );
    let (mut error, mut norm) = (0., 0.);
    for (&a, &b) in data
        .as_chunks::<4>()
        .0
        .iter()
        .zip(expected.as_chunks::<4>().0)
    {
        let x = f64::from(f32::from_le_bytes(a));
        let y = f64::from(f32::from_le_bytes(b));
        ensure!(x.is_finite() && y.is_finite(), "nonfinite output");
        error += (x - y) * (x - y);
        norm += y * y;
    }
    if norm == 0. {
        ensure!(error == 0., "nonzero result for a zero oracle");
        return Ok(0.);
    }
    Ok((error / norm).sqrt())
}

struct Trial<'a> {
    spec: &'a Experiment,
    fixture: PathBuf,
    oracles: Vec<Vec<u8>>,
}
impl Trial<'_> {
    fn measure(&self, runner: &Runner, dir: &Path) -> Result<(f64, Value)> {
        fs::create_dir(dir)?;
        let expand = |s: &str| {
            s.replace("{out}", &dir.to_string_lossy())
                .replace("{fixture}", &self.fixture.to_string_lossy())
        };
        let (program, args) = runner.args.split_first().context("empty runner command")?;
        let log = fs::File::create(dir.join("process.log"))?;
        let status = Command::new(expand(program))
            .args(args.iter().map(|a| expand(a)))
            .envs(runner.env.iter().map(|(key, value)| (key, expand(value))))
            .stdout(Stdio::from(log.try_clone()?))
            .stderr(Stdio::from(log))
            .status()?;
        ensure!(
            status.success(),
            "executor failed ({status}), see {}/process.log",
            dir.display()
        );
        let recorded: Value = serde_json::from_slice(&fs::read(dir.join(&runner.timing_file))?)?;
        let samples: Vec<f64> = serde_json::from_value(
            recorded
                .pointer(&runner.samples_pointer)
                .context("missing latency samples")?
                .clone(),
        )?;
        ensure!(
            samples.len() == self.spec.samples && samples.iter().all(|x| x.is_finite() && *x > 0.),
            "invalid timing samples"
        );
        let mut errors = BTreeMap::new();
        for (output, oracle) in self.spec.outputs.iter().zip(&self.oracles) {
            let error = agreement(&dir.join(&output.file), oracle)?;
            ensure!(
                error <= output.max_relative_l2,
                "{} relative L2 {error} exceeds {}",
                output.file.display(),
                output.max_relative_l2
            );
            errors.insert(&output.file, error);
        }
        let time = median(samples.clone());
        Ok((
            time,
            json!({"medianMs":time,"samplesMs":samples,"relativeL2":errors}),
        ))
    }
}

fn screen(trial: &Trial<'_>, output: &Path) -> Result<String> {
    let choices: Vec<_> = trial.spec.references.iter().collect();
    let mut scores = vec![Vec::new(); choices.len()];
    let mut records = Vec::new();
    for round in 0..2 {
        for i in 0..choices.len() {
            let j = if round == 0 { i } else { choices.len() - 1 - i };
            let (name, runner) = choices[j];
            let dir = output.join(format!("screen-{round}-{j}"));
            let result = match trial.measure(runner, &dir) {
                Ok((time, result)) => {
                    scores[j].push(time);
                    result
                }
                Err(err) => json!({"error":format!("{err:#}")}),
            };
            records.push(json!({"reference":name,"result":result}));
        }
    }
    fs::write(
        output.join("screening.json"),
        serde_json::to_vec_pretty(&records)?,
    )?;
    let (winner, _) = scores
        .into_iter()
        .enumerate()
        .filter(|(_, s)| s.len() == 2)
        .map(|(i, s)| (i, median(s)))
        .min_by(|a, b| a.1.total_cmp(&b.1))
        .context("no reference passed both screens; see screening.json")?;
    Ok(choices[winner].0.clone())
}

pub(crate) fn run(config: &Path, output: &Path) -> Result<()> {
    let config = config.canonicalize()?;
    let spec: Experiment = serde_json::from_slice(&fs::read(&config)?)?;
    ensure!(
        !spec.outputs.is_empty() && !spec.references.is_empty() && spec.samples >= 3,
        "empty comparison or too few samples"
    );
    let fixture = config
        .parent()
        .context("config directory")?
        .join(&spec.fixture)
        .canonicalize()?;
    let mut oracles = Vec::new();
    for o in &spec.outputs {
        ensure!(
            o.max_relative_l2.is_finite() && o.max_relative_l2 >= 0.,
            "invalid tolerance"
        );
        oracles.push(fs::read(fixture.join(&o.oracle))?);
    }
    let trial = Trial {
        spec: &spec,
        fixture,
        oracles,
    };
    fs::create_dir(output).context("use a fresh results directory")?;
    let output = output.canonicalize()?;
    fs::copy(config, output.join("config.json"))?;
    let winner = screen(&trial, &output)?;
    let mut times = [Vec::new(), Vec::new()];
    let mut records = Vec::new();
    for (i, side) in [0, 1, 1, 0, 1, 0, 0, 1].into_iter().enumerate() {
        let (label, runner) = if side == 0 {
            ("candidate", &spec.candidate)
        } else {
            (winner.as_str(), &spec.references[&winner])
        };
        let (time, result) = trial.measure(runner, &output.join(format!("confirm-{i}")))?;
        times[side].push(time);
        records.push(json!({"runner":label,"result":result}));
    }
    let [candidate, reference] = times.map(median);
    let report = json!({"selectedReference":winner,"candidateMs":candidate,"referenceMs":reference,
        "latencyReduction":1.-candidate/reference,"confirmation":records});
    fs::write(
        output.join("comparison.json"),
        serde_json::to_vec_pretty(&report)?,
    )?;
    println!("{winner}: {reference:.3} ms, candidate: {candidate:.3} ms");
    Ok(())
}
