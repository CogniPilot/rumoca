// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Sample the selected device from outside both learner processes.

use super::{Case, Context, Sample};
use anyhow::{Context as _, Result};
use std::{
    fs::{self, File},
    io::Write,
    path::Path,
    process::Command,
    sync::mpsc::{self, RecvTimeoutError},
    thread,
    time::{Duration, SystemTime, UNIX_EPOCH},
};

const PERIOD: Duration = Duration::from_secs(5);
const GPU: &str = "--query-gpu=pstate,utilization.gpu,utilization.memory,memory.used,clocks.sm,clocks.mem,power.draw,temperature.gpu";
const APPS: &str = "--query-compute-apps=pid,used_memory";

fn query(uuid: &str, fields: &str) -> Option<String> {
    let out = Command::new("nvidia-smi")
        .args(["-i", uuid, fields, "--format=csv,noheader,nounits"])
        .output()
        .ok()?;
    out.status
        .success()
        .then(|| String::from_utf8_lossy(&out.stdout).into_owned())
}

fn ours(mut pid: u32) -> bool {
    for _ in 0..32 {
        if pid == std::process::id() {
            return true;
        }
        if pid <= 1 {
            return false;
        }
        let Ok(status) = fs::read_to_string(format!("/proc/{pid}/status")) else {
            return false;
        };
        pid = status
            .lines()
            .find_map(|line| line.strip_prefix("PPid:"))
            .and_then(|s| s.trim().parse().ok())
            .unwrap_or_default();
    }
    false
}

fn background(rows: &str, is_ours: impl Fn(u32) -> bool) -> Option<(u32, u64)> {
    let mut other = (0, 0_u64);
    for line in rows.lines().filter(|s| !s.trim().is_empty()) {
        let (pid, memory) = line.split_once(',')?;
        if !is_ours(pid.trim().parse().ok()?) {
            other.0 += 1;
            other.1 = other.1.checked_add(memory.trim().parse().ok()?)?;
        }
    }
    Some(other)
}

fn sample(file: &mut File, uuid: &str) -> Result<()> {
    let now = SystemTime::now().duration_since(UNIX_EPOCH)?.as_millis();
    let load = fs::read_to_string("/proc/loadavg").unwrap_or_default();
    let avg = load.split_whitespace().next().unwrap_or("NA");
    let gpu = query(uuid, GPU).unwrap_or_default();
    let values: Vec<_> = gpu.trim().split(',').map(str::trim).collect();
    let stats = if values.len() == 8 {
        values.join("\t")
    } else {
        ["NA"; 8].join("\t")
    };
    let other = query(uuid, APPS).and_then(|s| background(&s, ours));
    let others = other.map_or_else(|| "NA\tNA".to_owned(), |(n, mem)| format!("{n}\t{mem}"));
    writeln!(file, "{now}\t{avg}\t{stats}\t{others}")?;
    Ok(())
}

pub(super) fn measure(ctx: &mut Context, case: &Case) -> Result<Vec<Sample>> {
    with_gpu_samples(ctx.machine.uuid.clone(), &ctx.out.join("gpu.tsv"), || {
        ctx.measure(case)
    })
}

pub(in crate::benchmark_cmd) fn with_gpu_samples<T>(
    uuid: String,
    path: &Path,
    run: impl FnOnce() -> Result<T>,
) -> Result<T> {
    let mut file = File::create_new(path)?;
    writeln!(
        file,
        "unix_ms\thost_load_1m\tpstate\tgpu_pct\tmemory_busy_pct\tused_mib\tsm_mhz\tmem_mhz\tpower_w\ttemp_c\tother_compute_processes\tother_compute_mib"
    )?;
    sample(&mut file, &uuid)?;
    let (finish, poll) = mpsc::channel::<()>();
    let worker = thread::spawn(move || -> Result<()> {
        while let Err(RecvTimeoutError::Timeout) = poll.recv_timeout(PERIOD) {
            sample(&mut file, &uuid)?;
        }
        sample(&mut file, &uuid)
    });
    let result = run();
    drop(finish);
    worker.join().ok().context("GPU sampling thread failed")??;
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn background_counts_only_other_processes_and_preserves_unknowns() {
        assert_eq!(
            background("1, 20\n2, 32\n3, 18\n", |p| p == 2),
            Some((2, 38))
        );
        assert_eq!(background("", |_| false), Some((0, 0)));
        assert_eq!(background("10, [N/A]", |_| false), None);
        assert!(ours(std::process::id()));
    }
}
