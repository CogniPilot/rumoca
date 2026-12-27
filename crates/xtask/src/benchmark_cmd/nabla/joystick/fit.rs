// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the shape of the external actor and Adam witness before replay.

use super::Run;
use anyhow::{Context, Result, ensure};
use std::{fs, path::Path};

fn size(dir: &Path, name: &str, bytes: u64) -> Result<()> {
    let path = dir.join(name);
    let actual = fs::metadata(&path)
        .with_context(|| path.display().to_string())?
        .len();
    ensure!(
        actual == bytes,
        "wrong {name} length. Got {actual}, expected {bytes}"
    );
    Ok(())
}

fn network(dir: &Path, name: &str, input: u32, hidden: &[u32], output: u32) -> Result<u64> {
    let widths: Vec<_> = std::iter::once(input)
        .chain(hidden.iter().copied())
        .chain([output])
        .collect();
    let recorded = fs::read(dir.join(name))?;
    ensure!(
        recorded
            .into_iter()
            .eq(widths.iter().flat_map(|n| n.to_le_bytes())),
        "wrong {name} layout"
    );
    widths.windows(2).try_fold(0u64, |offset, w| {
        let cells = (u64::from(w[0]) + 1) * u64::from(w[1]);
        offset.checked_add(cells).context("actor size overflow")
    })
}

pub(super) fn verify(run: &Run, dir: &Path) -> Result<()> {
    ensure!(
        dir.try_exists()? == run.capture_fit,
        "wrong regression capture mode"
    );
    if !run.capture_fit {
        return Ok(());
    }
    let hidden = run.trial.widths();
    let enc = network(dir, "enc.u32", 8, hidden, 32)?;
    let dec = network(dir, "dec.u32", 962, hidden, 29)?;
    let bytes = enc
        .checked_add(dec)
        .and_then(|v| v.checked_mul(4))
        .context("actor too large")?;
    for name in ["before", "gradient", "after", "mu", "nu"] {
        size(dir, &format!("{name}.f32"), bytes)?;
    }
    let rows = 64 * u64::from(run.worlds);
    let (steps, batch) = run.trial.fit_shape();
    let indices = (steps * batch).checked_mul(4).context("too many draws")?;
    for (name, bytes) in [
        ("hist.bf16", rows * 930 * 2),
        ("goal.bf16", rows * 8 * 2),
        ("ids.i32", indices),
        ("symmetry.f32", rows * 4),
        ("rates.f32", steps * 4),
        ("history_map.i32", 930 * 4),
        ("goal_map.i32", 8 * 4),
        ("action_map.i32", 29 * 4),
        ("key.i32", 8),
        ("loss.f32", 4),
    ] {
        size(dir, name, bytes)?;
    }
    println!(
        "Captured {steps} actor regression batches with {batch} draws for {} parameters",
        bytes / 4
    );
    Ok(())
}

pub(in crate::benchmark_cmd::nabla) fn regression_timing(output: &Path) -> Result<()> {
    let table = fs::read_to_string(output.join("wall.tsv"))?;
    let mut rows = table.lines();
    ensure!(
        rows.next() == Some("repeat\telapsed_ns"),
        "unexpected timing columns"
    );
    let mut times = [0_u64; 25];
    for (i, t) in times.iter_mut().enumerate() {
        let (index, ns) = rows
            .next()
            .and_then(|l| l.split_once('\t'))
            .context("missing replay time")?;
        *t = ns.parse()?;
        ensure!(
            index.parse::<usize>()? == i && *t > 0,
            "invalid replay timing"
        );
    }
    ensure!(rows.next().is_none(), "unexpected extra timing rows");
    times.sort_unstable();
    println!(
        "stage=upstream_actor_regression sample_count={} wall_median_ns={} min_ns={} max_ns={}",
        times.len(),
        times[12],
        times[0],
        times[24]
    );
    Ok(())
}
