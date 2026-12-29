// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::Result;
use std::collections::BTreeMap;

pub const FAMILY: &str = "device\tcompiler\tprecision\tproblem\tstage\texposure";
const COLUMNS: &str = "variant\tsplit\tblocks\tthreads\tlaunches\tresident\tregisters\tshared_bytes\tslots\tfp32\tint32\tshared\tlocal\tglobal\tcontrol\tspecial\tfixed_ns\telapsed_ns";

pub const TRAFFIC: &str = "loads\tload_bytes\tspill_stores\tspill_loads\tloop_loads";

#[derive(PartialEq, Eq, Debug)]
pub enum Split {
    Anchor,
    Fit,
    Holdout,
    Forecast,
}

pub struct Observation {
    pub split: Split,
    pub layout: [f64; 6],
    pub work: [f64; 8],
    pub traffic: Option<[f64; 7]>,
    pub fixed: f64,
    pub elapsed: Option<f64>,
}

pub type Family = BTreeMap<String, Observation>;
pub type Acquisition = BTreeMap<String, Family>;

fn counts<const N: usize>(fields: &[&str]) -> Result<[f64; N]> {
    let mut result = [0.; N];
    for (out, field) in result.iter_mut().zip(fields) {
        *out = f64::from(field.parse::<u32>()?);
    }
    Ok(result)
}

fn traffic(row: &[&str], work: &[f64; 8]) -> Result<Option<[f64; 7]>> {
    if row.len() == 24 {
        return Ok(None);
    }
    let [loads, bytes, stores, reloads, loops] = counts(&row[24..])?;
    if loads > work[4] || loops > loads || bytes < loads || bytes > 16. * loads {
        return Err("inconsistent local traffic counts".into());
    }
    Ok(Some([
        work[0],
        work[4],
        loads,
        bytes,
        stores + reloads,
        reloads,
        loops,
    ]))
}

fn observation(row: &[&str]) -> Result<Observation> {
    let split = match row[7] {
        "anchor" => Split::Anchor,
        "fit" => Split::Fit,
        "holdout" => Split::Holdout,
        "forecast" => Split::Forecast,
        _ => return Err("unknown split".into()),
    };
    let fixed: f64 = row[22].parse()?;
    if !fixed.is_finite() || fixed < 0. {
        return Err("invalid fixed cost".into());
    }
    let elapsed = match (row[23], &split) {
        ("-", Split::Forecast) => None,
        (_, Split::Forecast) => return Err("forecast must have no measured time".into()),
        (field, _) => {
            let ns: f64 = field.parse()?;
            if !ns.is_finite() || ns <= fixed {
                return Err("elapsed time must exceed fixed cost".into());
            }
            Some(ns)
        }
    };
    let work = counts(&row[14..22])?;
    Ok(Observation {
        split,
        layout: counts(&row[8..14])?,
        traffic: traffic(row, &work)?,
        work,
        fixed,
        elapsed,
    })
}

fn insert(data: &mut Acquisition, line: &str, columns: usize) -> Result<()> {
    let row: Vec<_> = line.split('\t').collect();
    if row.len() != columns
        || row
            .iter()
            .any(|s| s.is_empty() || s.contains(char::is_whitespace))
    {
        return Err(format!("expected {columns} nonempty tab-separated fields").into());
    }
    let family = data.entry(row[..6].join("\t")).or_default();
    if family
        .insert(row[6].to_owned(), observation(&row)?)
        .is_some()
    {
        return Err("duplicate variant within a family".into());
    }
    Ok(())
}

pub fn parse(input: &str) -> Result<Acquisition> {
    let mut lines = input.lines();
    let base = format!("{FAMILY}\t{COLUMNS}");
    let columns = match lines.next() {
        Some(head) if head == base => 24,
        Some(head) if head == format!("{base}\t{TRAFFIC}") => 29,
        _ => return Err("incorrect footprint header".into()),
    };
    let mut data = Acquisition::new();
    for (i, line) in lines.enumerate() {
        insert(&mut data, line, columns).map_err(|e| format!("input line {}: {e}", i + 2))?;
    }
    if data.is_empty() {
        return Err("empty acquisition".into());
    }
    Ok(data)
}
