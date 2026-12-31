// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Execute every assignment of a two-region graph, including required transfers.
//! Report regret against the best measured alternative, even when the plan loses.

use super::{
    Result,
    cases::{self, Split},
    data::{Data, median},
    device::{self, Device},
    learn::Models,
    measure,
    placement::{self, CPU, GPU, Job},
    topology,
};
use rumoca_exec_cuda::{CUdeviceptr, CudaGraph};
use rumoca_phase_schedule::layout::{self, Plan, Step};
use std::{
    fs::{self, File},
    io::{BufWriter, Write},
    path::Path,
    time::Instant,
};

struct Trial<'a, 'b> {
    job: Job,
    device: &'b Device<'a>,
    buffers: [CUdeviceptr; 3],
    graph: [CudaGraph<'a>; 2],
    host: [Vec<f64>; 3],
    expected: Vec<f64>,
}

impl<'a, 'b> Trial<'a, 'b> {
    fn prepare(device: &'b Device<'a>, job: Job) -> Result<Self> {
        let input = measure::inputs(job.n);
        let mut first = vec![0.; job.n];
        let mut expected = first.clone();
        measure::cpu_map(&input, &mut first, job.first)?;
        measure::cpu_map(&first, &mut expected, job.second)?;
        let graph = [
            device.graph(job.n, job.first, false)?,
            device.graph(job.n, job.second, true)?,
        ];
        let buffers = [device.input, device.output, device.input];
        Ok(Self {
            job,
            device,
            buffers,
            graph,
            host: [input, vec![f64::NAN; job.n], vec![f64::NAN; job.n]],
            expected,
        })
    }

    // Vary the first input on every invocation so an omitted computation
    // or transfer cannot reuse the previous invocation's correct result.
    fn change_input(&mut self) -> Result<()> {
        self.host[0][0] += 1. / 8192.;
        let mut first = [f64::NAN];
        measure::cpu_map(&self.host[0][..1], &mut first, self.job.first)?;
        measure::cpu_map(&first, &mut self.expected[..1], self.job.second)
    }

    fn execute(&mut self, plan: &Plan) -> Result<u128> {
        self.change_input()?;
        let driver = self.device.driver;
        if self.job.start == GPU {
            driver.copy_h2d(self.buffers[0], &self.host[0])?;
            driver.synchronize()?;
        }
        let start = Instant::now();
        for &step in &plan.steps {
            match step {
                Step::Run { region: 0 | 3, .. } => {}
                Step::Run {
                    region, variant: 0, ..
                } => {
                    let (src, dst) = self.host.split_at_mut(region);
                    let depth = if region == 1 {
                        self.job.first
                    } else {
                        self.job.second
                    };
                    measure::cpu_map(&src[region - 1], &mut dst[0], depth)?;
                }
                Step::Run {
                    region, variant: 1, ..
                } => self.device.run(&self.graph[region - 1])?,
                Step::Convert {
                    producer,
                    source: CPU,
                    target: GPU,
                    ..
                } => {
                    driver.copy_h2d(self.buffers[producer], &self.host[producer])?;
                    driver.synchronize()?;
                }
                Step::Convert {
                    producer,
                    source: GPU,
                    target: CPU,
                    ..
                } => {
                    driver.copy_d2h(&mut self.host[producer], self.buffers[producer])?;
                    driver.synchronize()?;
                }
                _ => return Err("unsupported scheduled action".into()),
            }
        }
        let elapsed = start.elapsed().as_nanos();
        if self.job.end == GPU {
            driver.copy_d2h(&mut self.host[2], self.buffers[2])?;
        }
        device::compare(&self.expected, &self.host[2])?;
        Ok(elapsed)
    }
}

fn candidates(job: &Job, data: &Data, models: &Models) -> Result<(usize, Vec<Plan>)> {
    let nodes = placement::priced(job, data, models)?;
    let selected = layout::plan(&nodes, 64)?;
    let mut options = Vec::new();
    for i in 0..4 {
        options.push(layout::plan_for(&nodes, &[0, i / 2, i % 2, 0])?);
    }
    let winner = options
        .iter()
        .position(|p| p.steps == selected.steps)
        .ok_or("missing selected plan")?;
    Ok((winner, options))
}

struct Report {
    raw: BufWriter<File>,
    summary: BufWriter<File>,
    regret: [Vec<f64>; 2],
}

impl Report {
    fn new() -> Result<Self> {
        let mut raw = BufWriter::new(File::create_new("placement-times.tsv")?);
        writeln!(raw, "job\tround\tposition\tassignment\telapsed_ns")?;
        let mut summary = BufWriter::new(File::create_new("placement-results.tsv")?);
        writeln!(
            summary,
            "job\tsplit\tpoints\tinput\tfirst\tsecond\toutput\tselected\tbest\tpredicted_ns\tcpu_cpu_ns\tcpu_gpu_ns\tgpu_cpu_ns\tgpu_gpu_ns\tregret_pct"
        )?;
        Ok(Self {
            raw,
            summary,
            regret: [Vec::new(), Vec::new()],
        })
    }

    fn measure(
        &mut self,
        id: usize,
        trial: &mut Trial<'_, '_>,
        selected: usize,
        plans: &[Plan],
        rounds: usize,
    ) -> Result<()> {
        let job = trial.job;
        let mut samples: [Vec<f64>; 4] = Default::default();
        let mut order = [0, 1, 2, 3];
        cases::mix(&mut order, 17 + id as u64);
        // Poison all non-input slots before an untimed pass of each assignment.
        for &i in &order {
            trial.host[1].fill(f64::NAN);
            trial.host[2].fill(f64::NAN);
            trial
                .device
                .driver
                .copy_h2d(trial.buffers[0], &trial.host[2])?;
            trial
                .device
                .driver
                .copy_h2d(trial.buffers[1], &trial.host[1])?;
            trial.device.driver.synchronize()?;
            trial.execute(&plans[i])?;
        }
        for r in 0..rounds {
            order.rotate_left(1);
            for (pos, &i) in order.iter().enumerate() {
                let elapsed = trial.execute(&plans[i])?;
                samples[i].push(elapsed as f64);
                writeln!(self.raw, "{id}\t{}\t{pos}\t{i}\t{elapsed}", r + 1)?;
            }
        }
        let times = samples.map(median);
        let best = (0..4)
            .min_by(|&i, &j| times[i].total_cmp(&times[j]))
            .unwrap();
        let ratio = times[selected] / times[best];
        let split = cases::split(job.n);
        self.regret[usize::from(split == Split::Test)].push(ratio);
        writeln!(
            self.summary,
            "{id}\t{split:?}\t{}\t{}\t{}\t{}\t{}\t{selected}\t{best}\t{}\t{}\t{}\t{}\t{}\t{:.4}",
            job.n,
            job.start,
            job.first,
            job.second,
            job.end,
            plans[selected].selection.duration_ns,
            times[0],
            times[1],
            times[2],
            times[3],
            100. * (ratio - 1.)
        )?;
        Ok(())
    }

    fn finish(mut self) -> Result<()> {
        self.raw.flush()?;
        self.summary.flush()?;
        for (name, ratios) in ["validation", "test"].into_iter().zip(self.regret) {
            let n = ratios.len();
            if n == 0 {
                continue;
            }
            let close = ratios.iter().filter(|&&t| t <= 1.05).count();
            let regret = (ratios.iter().map(|r| r.ln()).sum::<f64>() / n as f64).exp() - 1.;
            println!(
                "{name}: {close}/{n} within 5% of best, geometric mean regret {:.2}%",
                100. * regret
            );
        }
        Ok(())
    }
}

pub(crate) fn run(input: &Path, cubin: &Path, rounds: usize, test: bool) -> Result<()> {
    if rounds < 4 || rounds > 100 || !rounds.is_multiple_of(4) {
        return Err("use 4 to 100 rounds in complete rotations of four".into());
    }
    let data = Data::read(input)?;
    if data.device.is_empty() {
        return Err("expected a workstation acquisition".into());
    }
    let requested = data
        .cpus
        .iter()
        .map(|c| c.id.to_string())
        .collect::<Vec<_>>()
        .join(",");
    if topology::record(Some(&requested))? != data.cpus
        || fs::read("cpu.txt")? != fs::read(input.join("cpu.txt"))?
    {
        return Err("CPU or cache topology changed".into());
    }
    topology::pin(data.cpus[0].id)?;
    let models = Models::train(&data)?;
    device::with_device(cubin, |dev| {
        if fs::read("accelerator.tsv")? != fs::read(input.join("accelerator.tsv"))? {
            return Err("device or kernel resources changed".into());
        }
        let mut report = Report::new()?;
        for (i, job) in placement::suite().into_iter().enumerate() {
            if !test && cases::split(job.n) == Split::Test {
                continue;
            }
            let (selected, plans) = candidates(&job, &data, &models)?;
            let mut trial = Trial::prepare(dev, job)?;
            report.measure(i, &mut trial, selected, &plans, rounds)?;
        }
        report.finish()
    })
}
