// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Profile one separate replay, then predict the next uninstrumented update.

use crate::Result;
use rumoca_exec_cuda::{CudaDriver, CudaSubmissionCost};
use rumoca_phase_schedule::{Group, sensitivity};
use std::time::Instant;

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Resource {
    Submitter,
    Stream,
}

fn plan(samples: &[CudaSubmissionCost]) -> Result<Vec<Group<Resource>>> {
    let mut work = Vec::new();
    for sample in samples {
        let host = work.len();
        work.push(Group {
            resources: vec![Resource::Submitter],
            predecessors: vec![],
            duration_ns: Some(sample.submit.as_nanos().try_into()?),
        });
        work.push(Group {
            resources: vec![Resource::Stream],
            predecessors: vec![host],
            duration_ns: Some(sample.device.as_nanos().try_into()?),
        });
    }
    if work.is_empty() {
        return Err("calibration did not capture a graph submission".into());
    }
    Ok(work)
}

pub(crate) fn predict(
    driver: &CudaDriver,
    updates: usize,
    reset: impl FnOnce() -> Result<()>,
    update: impl FnOnce() -> Result<()>,
) -> Result<()> {
    if !crate::resident_limits::config().estimate_time {
        return Ok(());
    }
    reset()?;
    driver.synchronize()?;
    let samples = driver.calibrate_submissions(update)?;
    let start = Instant::now();
    let work = plan(&samples)?;
    let (estimate, response) = sensitivity::analyze(&work)?;
    let elapsed = start.elapsed();
    println!(
        "Predicted replay {:.6} ms over {updates} update(s), {} submissions, {} critical groups, CPU planning {:.3} us",
        estimate.makespan_ns() as f64 / 1e6,
        samples.len(),
        estimate.critical_path().len(),
        elapsed.as_secs_f64() * 1e6
    );
    if let Some((index, item)) = response
        .iter()
        .enumerate()
        .max_by_key(|(_, c)| c.saving_ns())
    {
        let resource = if index % 2 == 0 { "host" } else { "device" };
        let half = work[index].duration_ns.expect("measured duration") / 2;
        let shorter = item.replace_ns(half).expect("shorter schedule");
        println!(
            "Largest single-group opportunity at {resource} submission {}. Halving it saves {:.3} ms in the replay model. Maximum {:.3} ms",
            index / 2 + 1,
            (estimate.makespan_ns() - shorter) as f64 / 1e6,
            item.saving_ns() as f64 / 1e6
        );
    }
    Ok(())
}

#[test]
fn next_host_submission_overlaps_device_execution() -> Result<()> {
    let cost = CudaSubmissionCost {
        graph: 1,
        submit: std::time::Duration::from_nanos(5),
        device: std::time::Duration::from_nanos(10),
    };
    assert!(plan(&[]).is_err());
    let (estimate, response) = sensitivity::analyze(&plan(&[cost; 3])?)?;
    assert_eq!(response[1].saving_ns(), 5);
    assert_eq!(response[2].saving_ns(), 0);
    assert_eq!(estimate.makespan_ns(), 35);
    assert_eq!(estimate.groups()[2].start_ns, 5);
    assert_eq!(estimate.groups()[3].start_ns, 15);
    Ok(())
}
