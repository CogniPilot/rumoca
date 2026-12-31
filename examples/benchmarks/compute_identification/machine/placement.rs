// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Map deployments include the original input location and the consumer of the result.
//! The solver owns which copies to make. Measurements here use ordinary host vectors.

use super::{
    Result,
    cases::{self, Split},
    data::Data,
    learn::Models,
};
#[cfg(test)]
use rumoca_phase_schedule::layout::Plan;
use rumoca_phase_schedule::layout::{self, Region, Variant};
use std::{collections::BTreeMap, fs::File, io::Write};

pub const CPU: u32 = 0;
pub const GPU: u32 = 1;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Job {
    pub n: usize,
    pub start: u32,
    pub first: usize,
    pub second: usize,
    pub end: u32,
}

pub fn suite() -> Vec<Job> {
    let mut jobs = Vec::new();
    for power in [5, 7, 9, 11, 13, 15, 17] {
        for (multiple, light, heavy) in [(6, 3, 48), (7, 5, 96)] {
            let n = (1 << power) * multiple / 4;
            for (first, second) in [
                (light, heavy),
                (heavy, light),
                (light, light),
                (heavy, heavy),
            ] {
                for start in [CPU, GPU] {
                    for end in [CPU, GPU] {
                        jobs.push(Job {
                            n,
                            start,
                            first,
                            second,
                            end,
                        });
                    }
                }
            }
        }
    }
    cases::mix(&mut jobs, 71);
    jobs
}

fn variant(input: Option<u32>, here: u32, ns: u64, upload: u64, download: u64) -> Variant {
    let (target, duration) = if here == CPU {
        (GPU, upload)
    } else {
        (CPU, download)
    };
    Variant {
        inputs: input.into_iter().collect(),
        output: here,
        duration_ns: ns,
        conversions: BTreeMap::from([(target, duration)]),
    }
}

fn regions(start: u32, end: u32, upload: u64, download: u64, costs: &[[u64; 2]]) -> Vec<Region> {
    let mut nodes = vec![Region {
        inputs: vec![],
        variants: vec![variant(None, start, 0, upload, download)],
    }];
    for (r, [host, device]) in costs.iter().copied().enumerate() {
        nodes.push(Region {
            inputs: vec![r],
            variants: vec![
                variant(Some(CPU), CPU, host, upload, download),
                variant(Some(GPU), GPU, device, upload, download),
            ],
        });
    }
    nodes.push(Region {
        inputs: vec![costs.len()],
        variants: vec![variant(Some(end), end, 0, 0, 0)],
    });
    nodes
}

#[cfg(test)]
fn plan(job: &Job, upload: u64, download: u64, costs: [[u64; 2]; 2]) -> Result<Plan> {
    Ok(layout::plan(
        &regions(job.start, job.end, upload, download, &costs),
        64,
    )?)
}

pub(crate) fn priced(job: &Job, data: &Data, model: &Models) -> Result<Vec<Region>> {
    graph(
        data,
        model,
        job.n,
        [job.start, job.end],
        false,
        &[job.first, job.second],
    )
}

pub(crate) fn graph(
    data: &Data,
    model: &Models,
    points: usize,
    locations: [u32; 2],
    pinned: bool,
    depths: &[usize],
) -> Result<Vec<Region>> {
    let n = points.checked_mul(8).ok_or("size overflow")?;
    let upload = model.cost(data, if pinned { "pinned_upload" } else { "upload" }, n, 0)?;
    let download = model.cost(
        data,
        if pinned {
            "pinned_download"
        } else {
            "download"
        },
        n,
        0,
    )?;
    let prices = |d| -> Result<[u64; 2]> {
        Ok([
            model.cost(data, "cpu_map", n, d)?,
            model.cost(data, "gpu_map", n, d)?,
        ])
    };
    let costs = depths
        .iter()
        .copied()
        .map(prices)
        .collect::<Result<Vec<_>>>()?;
    Ok(regions(
        locations[0],
        locations[1],
        upload,
        download,
        &costs,
    ))
}

pub(crate) fn decisions(data: &Data, model: &Models, test: bool) -> Result<()> {
    if data.device.is_empty() {
        return Ok(());
    }
    let mut out = File::create_new("placement.tsv")?;
    writeln!(
        out,
        "points\tinput\tfirst_depth\tsecond_depth\toutput\tfirst_processor\tsecond_processor\tupload_ns\tdownload_ns\ttransfers\tpredicted_ns"
    )?;
    for job in suite() {
        if !test && cases::split(job.n) == Split::Test {
            continue;
        }
        let nodes = priced(&job, data, model)?;
        let upload = nodes[1].variants[0].conversions[&GPU];
        let download = nodes[1].variants[1].conversions[&CPU];
        let solved = layout::plan(&nodes, 64)?;
        let choices = &solved.selection.choices;
        let transfers = solved.steps.len() - choices.len();
        writeln!(
            out,
            "{}\t{}\t{}\t{}\t{}\t{}\t{}\t{upload}\t{download}\t{transfers}\t{}",
            job.n,
            job.start,
            job.first,
            job.second,
            job.end,
            choices[1],
            choices[2],
            solved.selection.duration_ns
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn jointly_moving_two_stages_escapes_a_strict_local_minimum() {
        // With both endpoints on CPU either edit alone is worse. Moving
        // both stages pays the upload and download only once each.
        let nodes = regions(CPU, CPU, 6, 6, &[[10, 2]; 2]);
        let time = |a, b| {
            layout::plan_for(&nodes, &[0, a, b, 0])
                .unwrap()
                .selection
                .duration_ns
        };
        assert_eq!(
            [time(0, 0), time(0, 1), time(1, 0), time(1, 1)],
            [20, 24, 24, 16]
        );
        let winner = layout::plan(&nodes, 64).unwrap().selection;
        assert_eq!(winner.choices, [0, 1, 1, 0]);
        assert_eq!(winner.duration_ns, 16);
    }

    #[test]
    fn crossing_cost_and_required_output_can_change_the_decision() {
        let mut job = Job {
            n: 5,
            start: CPU,
            first: 3,
            second: 7,
            end: CPU,
        };
        let prices = [[4, 15], [40, 3]];
        let cheap = plan(&job, 2, 3, prices).unwrap();
        assert_eq!(cheap.selection.choices, [0, 0, 1, 0]);
        assert_eq!(cheap.selection.duration_ns, 12);
        let expensive = plan(&job, 2, 100, prices).unwrap();
        assert_eq!(expensive.selection.choices, [0, 0, 0, 0]);
        job.end = GPU;
        assert_eq!(plan(&job, 2, 100, prices).unwrap().selection.duration_ns, 9);
    }
}
