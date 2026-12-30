// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Ordered node durations from an Nsight Systems SQLite export.
use super::{Record, Result};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
    process::Command,
};

pub(super) fn read(sqlite: &Path, path: &Path) -> Result<String> {
    let out = Command::new(sqlite)
        .args([
            "-readonly",
            "-batch",
            "-safe",
            "-bail",
            "-noheader",
            "-tabs",
        ])
        .arg(path.canonicalize()?)
        .arg(include_str!("trace.sql"))
        .output()?;
    if !out.status.success() {
        return Err(format!(
            "{}: {}",
            path.display(),
            String::from_utf8_lossy(&out.stderr)
        )
        .into());
    }
    Ok(String::from_utf8(out.stdout)?)
}

pub(super) struct Row<'a> {
    pub name: &'a str,
    pub blocks: u32,
    pub threads: u32,
    pub ns: u64,
}

pub(super) struct Trace<'a> {
    pub device: &'a str,
    pub forward: Vec<Row<'a>>,
    pub reverse: Vec<Row<'a>>,
    pub forward_calls: u64,
}

fn argument(args: &[&str], key: &str) -> Result<Option<u64>> {
    let mut value = None;
    for (i, arg) in args.iter().enumerate() {
        let next = if *arg == key {
            Some(*args.get(i + 1).ok_or("missing argument")?)
        } else {
            arg.strip_prefix(key).and_then(|s| s.strip_prefix('='))
        };
        if let Some(next) = next
            && value.replace(next.parse()?).is_some()
        {
            return Err(format!("duplicate argument {key}").into());
        }
    }
    Ok(value)
}

fn options(args: &[&str], run: &Record, mask: u64) -> Result<()> {
    let s = &run.sample;
    if argument(args, "--recompute-mask")?.unwrap_or(0) != mask
        || argument(args, "--probe-updates")? != Some(run.outcomes.len() as u64)
        || argument(args, "--worlds")?.is_some_and(|n| n != u64::from(s.worlds))
        || !args.contains(&"--cache-products")
        || !args.contains(&"--record-execution") && !args.contains(&"--execution-id")
    {
        return Err("Nsight arguments do not match the recorded probe".into());
    }
    Ok(())
}

impl<'a> Trace<'a> {
    pub(super) fn parse(text: &'a str, run: &Record, mask: u64) -> Result<Self> {
        let mut lines = text.lines().peekable();
        let mut args = Vec::new();
        while let Some(s) = lines.next_if(|s| s.starts_with("arg\t")) {
            args.push(&s[4..]);
        }
        options(&args, run, mask)?;
        let mut trace = Trace {
            device: "",
            forward: Vec::new(),
            reverse: Vec::new(),
            forward_calls: 0,
        };
        let mut nodes = BTreeSet::new();
        let mut graphs = BTreeMap::new();
        let updates = (run.outcomes.len() as u64)
            .checked_sub(1)
            .filter(|x| *x > 0)
            .ok_or("no warm updates")?;
        let mut cumulative = 0_u128;
        let ticks = updates
            .checked_mul(u64::from(run.sample.horizon))
            .ok_or("update count overflow")?;
        for line in lines {
            let row: Vec<_> = line.split('\t').collect();
            let [
                device,
                role,
                graph,
                node,
                name,
                blocks,
                threads,
                count,
                calls,
                elapsed,
            ] = row[..]
            else {
                return Err("unexpected kernel schema".into());
            };
            let graph = graph.parse::<u64>()?;
            let node = node.parse::<u64>()?;
            let calls = calls.parse::<u64>()?;
            if device.is_empty()
                || (!trace.device.is_empty() && device != trace.device)
                || !nodes.insert((graph, node))
                || count.parse::<u64>()? != updates
                || graphs
                    .insert(role, (graph, calls))
                    .is_some_and(|v| v != (graph, calls))
            {
                return Err("mixed devices, graphs, nodes or update counts".into());
            }
            trace.device = device;
            let elapsed = u128::from(elapsed.parse::<u64>()?);
            cumulative = cumulative
                .checked_add(elapsed)
                .ok_or("actor trace overflow")?;
            let ns = ((elapsed + u128::from(updates) / 2) / u128::from(updates)).try_into()?;
            let row = Row {
                name,
                blocks: blocks.parse()?,
                threads: threads.parse()?,
                ns,
            };
            if row.blocks == 0 || row.threads == 0 || row.ns == 0 || name.is_empty() {
                return Err("invalid launch dimensions or elapsed time".into());
            }
            match role {
                "forward" if calls >= ticks => {
                    trace.forward_calls = calls;
                    trace.forward.push(row);
                }
                "reverse" if calls == ticks => trace.reverse.push(row),
                _ => return Err("incomplete actor graph trace".into()),
            }
        }
        if graphs.len() != 2 || graphs["forward"].0 == graphs["reverse"].0 {
            return Err("expected exactly one actor graph per sweep".into());
        }
        if cumulative > u128::from(run.sample.elapsed_ns) * u128::from(updates) {
            return Err("actor trace exceeds recorded wall time".into());
        }
        Ok(trace)
    }
}
