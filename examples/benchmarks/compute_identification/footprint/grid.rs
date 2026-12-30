// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Offline grid transfer for the same two compiled variants at two launch sizes.

use super::{FAMILY, Family, Observation, Result, Split, anchor, data, footprint, launch_curve};
use std::fmt::Write;

fn matched(target: &Observation, reference: &Observation) -> bool {
    target.layout[0] != reference.layout[0]
        && target.layout[1..] == reference.layout[1..]
        && target.fixed == reference.fixed
        && target.work == reference.work
        && target.traffic == reference.traffic
}

fn predict(base: &Observation, source: &Observation, fit: &Observation) -> Result<[f64; 3]> {
    // A single measured grid pins both endpoints. Compare three priors for
    // the variable cost: measured control, number of blocks and constant.
    let fixed = base.fixed;
    let sample = [
        source.layout[0],
        fit.elapsed.ok_or("missing candidate time")? - fixed,
        source.elapsed.ok_or("missing reference control")? - fixed,
        source.layout[0],
        1.,
    ];
    let query = [
        base.layout[0],
        base.elapsed.ok_or("missing target control")? - fixed,
        base.layout[0],
        1.,
    ];
    let (variable,) =
        launch_curve::apply(&sample, &sample, &query).map_err(|e| format!("launch curve {e:?}"))?;
    let estimates = variable.map(|ns| ns + fixed);
    if estimates.iter().any(|ns| !ns.is_finite() || *ns <= fixed) {
        return Err("invalid grid transfer".into());
    }
    Ok(estimates)
}

fn compare(rows: &mut String, key: &str, family: &Family, reference: &Family) -> Result<()> {
    let (id, base) = anchor(family)?;
    let (other, source) = anchor(reference)?;
    if id != other || !matched(base, source) {
        return Err("different control or unsupported grid change".into());
    }
    let mut count = 0;
    for (variant, row) in family {
        if !matches!(row.split, Split::Holdout | Split::Forecast) {
            continue;
        }
        let fit = reference.get(variant).ok_or("missing reference variant")?;
        if fit.split != Split::Fit || !matched(row, fit) {
            return Err(format!("expected matching fit for {variant}").into());
        }
        // Check geometry and counts within each grid. We have a direct
        // measurement even when this binary enters a new spill regime.
        footprint(row, base)?;
        footprint(fit, source)?;
        let [ratio, linear, constant] = predict(base, source, fit)?;
        let ns = row
            .elapsed
            .map_or_else(|| "-".to_owned(), |n| n.to_string());
        writeln!(
            rows,
            "{key}\t{id}\t{variant}\t{}\t{}\t{ratio}\t{linear}\t{constant}\t{ns}",
            source.layout[0], base.layout[0]
        )?;
        count += 1;
    }
    if count == 0 || count + 1 != reference.len() {
        return Err("expected one reference fit per holdout or forecast".into());
    }
    Ok(())
}

pub(super) fn replay(input: &str, reference: &str) -> Result<String> {
    let target = data::parse(input)?;
    let reference = data::parse(reference)?;
    if !target.keys().eq(reference.keys()) {
        return Err("different grid families".into());
    }
    let mut rows = format!(
        "{FAMILY}\tcontrol_variant\tvariant\treference_blocks\tblocks\tratio_ns\tlinear_ns\tconstant_ns\telapsed_ns\n"
    );
    for (key, family) in target {
        compare(&mut rows, &key, &family, &reference[&key])
            .map_err(|e| format!("family {key}: {e}"))?;
    }
    Ok(rows)
}
