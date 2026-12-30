//! Headless hardware survey. Calibration and model queries are independent.
mod inventory;
mod prediction;
mod runtime;
mod training;
use crate::timing::{
    predictor,
    probes::Observation,
    processor::{self, Curve, Sample},
    solve::{Export, Selection},
};
use inventory::Host;
use prediction::{Prediction, Query};
use serde::{Deserialize, Serialize};
use std::{
    fs,
    io::{self, Read, Write},
    path::{Path, PathBuf},
};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

#[derive(clap::Subcommand)]
pub enum Command {
    /// Inspect host capabilities, run CPU probes or price an exported Solve graph.
    Hardware(Options),
    /// Plan or validate complete training updates from Lab measurements on stdin.
    TrainingSchedule,
}

#[derive(clap::Args)]
pub struct Options {
    /// Print a machine-readable report with measurements and placements.
    #[arg(long)]
    json: bool,
    /// Read a saved CPU and device calibration without probing this host.
    #[arg(long, value_name = "PATH")]
    profile: Option<PathBuf>,
    /// Save a reusable calibration without any model data.
    #[arg(long, value_name = "PATH")]
    save_profile: Option<PathBuf>,
    /// Solve IR from rumoca compile --emit solve-json, or - for standard input.
    #[arg(long, value_name = "PATH")]
    solve_json: Option<PathBuf>,
    #[arg(long, hide = true, requires = "solve_json")]
    source_model: Option<String>,
    /// Select derivative, implicit, residual, manifold, initial, discrete or discrete-map.
    #[arg(long, requires = "solve_json")]
    block: Option<String>,
    /// Select a zero-based output of the checked block.
    #[arg(long, requires = "solve_json")]
    output_index: Option<usize>,
    /// Select roots by node number. Repeat to price a union of expressions.
    #[arg(long, requires = "solve_json")]
    node: Vec<usize>,
    /// Cut predecessor traversal at these already available CPU inputs.
    #[arg(long, requires = "solve_json")]
    input_node: Vec<usize>,
    /// Request this result in GPU memory. Use --node as well for both consumers.
    #[arg(long, requires = "solve_json", conflicts_with = "direct_check")]
    gpu_node: Vec<usize>,
    /// Cut traversal at an intermediate already resident in GPU memory.
    #[arg(long, requires = "solve_json", conflicts_with = "direct_check")]
    gpu_input_node: Vec<usize>,
    /// Number of independent evaluations per batch.
    #[arg(long, requires = "solve_json")]
    instances: Option<u64>,
    /// Hypothetical arithmetic width in bits, overriding the estimate only.
    #[arg(long, requires = "solve_json")]
    estimate_bits: Option<u32>,
    /// Compare hypothetical widths at or above this minimum using ordered reductions.
    #[arg(long, value_parser = ["32","64"], conflicts_with_all=["estimate_bits", "observed_ns"], requires="solve_json")]
    min_bits: Option<String>,
    /// Repeated warmed durations of the same selected batch, in nanoseconds.
    #[arg(
        long,
        value_delimiter = ',',
        value_name = "NS,...",
        requires = "solve_json"
    )]
    observed_ns: Vec<u64>,
    /// Which reduction policy's selected deployment to compare.
    #[arg(long, value_parser=["ordered","fixed-tree","atomic"],requires="observed_ns")]
    order: Option<String>,
    #[arg(long,hide=true,requires_all=["solve_json","profile","observed_ns"])]
    direct_check: bool,
    #[arg(long, hide = true, requires = "direct_check")]
    runtime_rk: bool,
    #[arg(long, hide = true, conflicts_with = "profile")]
    runtime_probes: Option<String>,
}

impl Options {
    fn candidates(&self, path: &Path) -> Result<Vec<Query>> {
        if let Some(id) = self
            .input_node
            .iter()
            .find(|i| self.gpu_input_node.contains(i))
        {
            return Err(format!("Input node {id} needs a single initial device").into());
        }
        let selected = Selection {
            block: self.block.clone(),
            output_index: self.output_index,
            node: self.node.iter().chain(&self.gpu_node).copied().collect(),
            input_node: self
                .input_node
                .iter()
                .chain(&self.gpu_input_node)
                .copied()
                .collect(),
            instances: self.instances.unwrap_or(1),
            estimate_bits: self.estimate_bits,
        };
        let mut wire = Vec::new();
        if path == Path::new("-") {
            io::stdin().lock().read_to_end(&mut wire)?;
        } else {
            wire = fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
        }
        Ok(
            Export::alternatives(&wire, &selected, self.min_bits.is_some())?
                .into_iter()
                .map(|export| Query::new(export, &self.node, &self.gpu_node, &self.gpu_input_node))
                .collect(),
        )
    }
}

impl Command {
    pub fn run(self) -> Result<()> {
        let Self::Hardware(options) = self else {
            return training::run();
        };
        let candidates = options
            .solve_json
            .as_deref()
            .map(|p| options.candidates(p))
            .transpose()?;
        let profile = match &options.profile {
            Some(path) => Profile::load(path)?,
            None => Profile::measure(options.runtime_probes.as_deref())?,
        };
        if let Some(path) = options.save_profile {
            fs::write(&path, serde_json::to_vec_pretty(&profile)?)
                .map_err(|e| format!("{}: {e}", path.display()))?;
        }
        let start = std::time::Instant::now();
        let hardware = predictor::calibrate(&profile.processor, &profile.device);
        let fit_ms = start.elapsed().as_secs_f64() * 1000.;
        let planning = std::time::Instant::now();
        let floor = options
            .min_bits
            .as_deref()
            .map(str::parse::<u32>)
            .transpose()?;
        let graph = candidates
            .map(|exports| prediction::select(exports, floor, &hardware))
            .transpose()?;
        let cpu_rhs = graph
            .as_ref()
            .filter(|_| {
                (!options.direct_check || options.runtime_rk)
                    && options.node.is_empty()
                    && options.input_node.is_empty()
                    && options.gpu_node.is_empty()
                    && options.gpu_input_node.is_empty()
            })
            .and_then(|g| runtime::estimate(&g.export, &profile.runtime));
        if options.direct_check {
            let graph = graph.ok_or("A direct measurement requires Solve IR")?;
            prediction::direct(
                graph.export,
                &hardware,
                fit_ms,
                &options.observed_ns,
                cpu_rhs,
            );
            return Ok(());
        }
        let mut prediction =
            graph.map(|export| Prediction::new(options.source_model, export, &hardware));
        let plan_ms = planning.elapsed().as_secs_f64() * 1000.;
        let curves = processor::curves(&profile.processor);
        if let Some(query) = &mut prediction
            && !options.observed_ns.is_empty()
        {
            query.check(
                options.order.as_deref().unwrap_or("ordered"),
                &options.observed_ns,
            )?;
        }
        let report = Report {
            profile,
            fit_ms,
            plan_ms,
            minimum_bits: floor,
            curves,
            prediction,
            cpu_rhs,
        };
        let mut stream = io::stdout().lock();
        if options.json {
            serde_json::to_writer_pretty(&mut stream, &report)?;
            writeln!(stream)?;
        } else {
            report.write(&mut stream)?;
        }
        Ok(())
    }
}

#[derive(Serialize, Deserialize)]
struct Profile {
    #[serde(default)]
    host: serde_json::Value,
    processor: Vec<Sample>,
    #[serde(default)]
    device: Vec<Observation>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    runtime: Vec<runtime::Probe>,
}

impl Profile {
    fn measure(runtime: Option<&str>) -> Result<Self> {
        let host = serde_json::to_value(Host::read())?;
        Ok(Self {
            host,
            processor: processor::measure(),
            device: Vec::new(),
            runtime: runtime
                .map(serde_json::from_str)
                .transpose()?
                .unwrap_or_default(),
        })
    }

    fn load(path: &Path) -> Result<Self> {
        let bytes = fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
        let profile: Self = serde_json::from_slice(&bytes)
            .map_err(|e| format!("Invalid hardware profile {}: {e}", path.display()))?;
        if profile.processor.is_empty() && profile.device.is_empty() {
            return Err("Profile contains no CPU or accelerator measurements".into());
        }
        Ok(profile)
    }
}

#[derive(Serialize)]
struct Report {
    fit_ms: f64,
    plan_ms: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    minimum_bits: Option<u32>,
    #[serde(flatten)]
    profile: Profile,
    curves: Vec<Curve>,
    #[serde(skip_serializing_if = "Option::is_none")]
    prediction: Option<Prediction>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cpu_rhs: Option<runtime::Estimate>,
}

impl Report {
    fn write(&self, output: &mut impl Write) -> io::Result<()> {
        if let Ok(host) = serde_json::from_value::<Host>(self.profile.host.clone()) {
            host.write(output)?;
        }
        writeln!(
            output,
            "Calibration  {} CPU samples · {} device samples",
            self.profile.processor.len(),
            self.profile.device.len()
        )?;
        if let Some(prediction) = &self.prediction {
            if let Some(width) = self.minimum_bits {
                writeln!(
                    output,
                    "Timing study · minimum {width} bits · fastest priced ordered plan uses {} bits. Runtime precision is unchanged.",
                    prediction.precision()
                )?;
            }
            if let Some(rhs) = &self.cpu_rhs {
                writeln!(
                    output,
                    "Native CPU {} · {} lanes · {} ns ({})",
                    rhs.scope, rhs.width, rhs.median_ns, rhs.method
                )?;
            }
            writeln!(
                output,
                "Calibration fit {:.3} ms · planning {:.3} ms",
                self.fit_ms, self.plan_ms
            )?;
            return prediction.write(output);
        }
        writeln!(
            output,
            "\nCPU probes · warmed median time per operation, read, or matrix multiply-add"
        )?;
        writeln!(
            output,
            "{:<11} {:>7} {:>6} {:>5} {:>5} {:>5} {:>11} {:>11}",
            "Operation", "KiB", "Bits", "Depth", "Side", "Tile", "ns/item", "p95"
        )?;
        for s in &self.profile.processor {
            writeln!(
                output,
                "{:<11} {:>7} {:>6} {:>5} {:>5} {:>5} {:>11.3} {:>11.3}",
                s.kind,
                s.bytes / 1024,
                s.precision,
                s.depth,
                s.side,
                s.tile,
                s.ns,
                s.p95_ns
            )?;
        }
        writeln!(
            output,
            "\nEstimated time for one complete sweep at an intermediate size"
        )?;
        writeln!(
            output,
            "{:<10} {:>5} {:>5} {:>4} {:>10} {:>10} {:>8} {:>9}",
            "Operation", "Bits", "Depth", "Tile", "Fit", "Validation", "KiB", "ms"
        )?;
        for row in &self.curves {
            let error = row
                .error_percent
                .map(|v| format!("{v:.2}%"))
                .unwrap_or_else(|| "—".into());
            if let Some(s) = row.estimates.get(row.estimates.len() / 2) {
                writeln!(
                    output,
                    "{:<10} {:>5} {:>5} {:>4} {:>10} {:>10} {:>8} {:>9.5}",
                    row.kind,
                    row.precision,
                    row.depth,
                    row.tile,
                    row.method,
                    error,
                    s.bytes / 1024,
                    s.sweep_ms
                )?;
            }
        }
        writeln!(
            output,
            "Validation shows multiplicative error on held-out sizes (5 or more sizes required)."
        )
    }
}

impl Host {
    fn write(&self, output: &mut impl Write) -> io::Result<()> {
        writeln!(output, "{}", self.system)?;
        for package in &self.processors {
            write!(output, "CPU  {}", package.name)?;
            if let Some(cores) = package.cores {
                write!(output, " · {cores} cores")?;
            }
            if let Some(threads) = package.threads {
                write!(output, " · {threads} threads")?;
            }
            writeln!(output)?;
        }
        if let Some(n) = self.available_threads {
            writeln!(output, "Available threads  {n}")?;
        }
        if !self.features.is_empty() {
            writeln!(output, "Features  {}", self.features.join(" "))?;
        }
        for cache in &self.caches {
            writeln!(
                output,
                "L{} {}  {} × {} KiB · {} B lines",
                cache.level,
                cache.kind,
                cache.instances,
                cache.bytes / 1024,
                cache.line_bytes
            )?;
        }
        if self.graphics.is_empty() {
            writeln!(output, "Graphics inventory unavailable")?;
        }
        for gpu in &self.graphics {
            write!(output, "Graphics  {}", gpu.name)?;
            for field in [&gpu.device_type, &gpu.driver, &gpu.backend]
                .into_iter()
                .flatten()
            {
                write!(output, " · {field}")?;
            }
            writeln!(output)?;
        }
        Ok(())
    }
}
