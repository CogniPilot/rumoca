// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use crate::{
    Request,
    training_cost::{Measurement, MemoryBasis},
};
use clap::Parser;
use graph::{Layer, Source};

fn example() -> Result<(Experiment, Search, Table<()>)> {
    let schedule = Key::from([("cache_products".into(), 1)]);
    let base = Measurement {
        deployment: "campaign".into(),
        memory_basis: MemoryBasis::Process,
        horizon: 64,
        worlds: 10,
        elapsed_ns: 100,
        resident_bytes: 1000,
        schedule: schedule.clone(),
    };
    let profile = Experiment::fit(vec![base])?;
    let mut search = Search::new(
        &Request::parse_from([
            "schedule",
            "--input",
            "a",
            "--output",
            "b",
            "--memory-mib",
            "1",
            "--reserve-mib",
            "0",
            "--worlds",
            "auto",
        ]),
        &profile,
    )?;
    search.budget = 750;
    let layer = |index, source, bytes| Layer {
        index,
        source,
        input: 8,
        output: 8,
        keep_ns: 1,
        replay_ns: 6,
        restore_ns: 15,
        persistent_bytes: bytes,
    };
    let table = Table {
        version: 1,
        device: "device".into(),
        campaign: "campaign".into(),
        worlds: 10,
        horizon: 64,
        schedule,
        source_ns: 11,
        allowance_bytes: 0,
        shape: None,
        layers: vec![
            layer(0, Source::Input, 100),
            layer(1, Source::Previous, 155),
            layer(63, Source::Input, 150),
        ],
    };
    Ok((profile, search, table))
}

#[test]
fn shared_input_is_paid_once_and_replay_of_a_boundary_can_be_avoided() -> Result<()> {
    let (mut fit, search, table) = example()?;
    assert!(search.select(&fit).is_err());
    propose(&mut fit, &search, table, 256)?;
    let best = search.select(&fit)?;
    assert_eq!(best.estimate.resident_bytes, 745);
    assert_eq!(best.estimate.elapsed_ns, 121);
    assert_eq!(best.schedule["recompute_low"], 3);
    assert_eq!(best.schedule["recompute_high"], 0);
    assert!(matches!(best.estimate.source, crate::Source::Layout { .. }));
    assert!(measured(&fit.model, best.schedule, best.worlds).is_none());
    Ok(())
}

#[test]
fn admits_a_high_bit_and_rejects_an_unmatched_table() -> Result<()> {
    let (mut fit, mut search, mut table) = example()?;
    search.budget = 600;
    propose(&mut fit, &search, table.clone(), 256)?;
    let best = search.select(&fit)?;
    assert_eq!(best.estimate.elapsed_ns, 126);
    assert_eq!(best.schedule["recompute_high"], 1 << 31);
    table.worlds = 11;
    assert!(propose(&mut fit, &search, table.clone(), 256).is_err());
    table.worlds = 10;
    table.layers[1].input = 7;
    assert!(propose(&mut fit, &search, table.clone(), 256).is_err());
    table.layers[1].input = 8;
    assert!(propose(&mut fit, &search, table.clone(), 1).is_err());
    table.campaign = "other".into();
    assert!(propose(&mut fit, &search, table, 256).is_err());
    Ok(())
}

#[test]
fn cannot_count_a_layout_forecast_as_measured() -> Result<()> {
    let (mut fit, mut search, table) = example()?;
    propose(&mut fit, &search, table, 256)?;
    search.measured_only = true;
    assert!(search.select(&fit).is_err());
    Ok(())
}

#[test]
fn forcing_a_layer_reoptimizes_the_rest_at_the_same_capacity() -> Result<()> {
    let (mut fit, search, table) = example()?;
    let explained = propose(&mut fit, &search, table, 256)?.unwrap();
    assert_eq!(explained.recomputed, [0, 1]);
    assert_eq!(explained.optimum_ns, 121);
    let alt = &explained.alternatives[1];
    assert_eq!(alt.layer, 1);
    assert!(!alt.force_recompute);
    let plan = alt.plan.as_ref().unwrap();
    assert_eq!(plan.recomputed, [0, 63]);
    assert_eq!(plan.resident_bytes, 750);
    assert_eq!(plan.extra_ns, 0);
    let alt = &explained.alternatives[0];
    let plan = alt.plan.as_ref().unwrap();
    assert_eq!(plan.recomputed, [1, 63]);
    assert_eq!(plan.resident_bytes, 695);
    assert_eq!(plan.extra_ns, 15);
    toml::to_string(&explained)?;
    Ok(())
}

#[test]
fn allowance_is_reserved_before_optimization_and_applied_to_the_plan() -> Result<()> {
    let (mut fit, search, mut table) = example()?;
    table.allowance_bytes = 60;
    let forecast = propose(&mut fit, &search, table, 256)?.unwrap();
    assert_eq!(forecast.recomputed, [0, 1, 63]);
    assert!(
        forecast
            .alternatives
            .iter()
            .all(|a| !a.feasible && a.plan.is_none())
    );
    let best = search.select(&fit)?;
    assert_eq!(best.estimate.allowance_bytes, 60);
    assert_eq!(best.estimate.resident_bytes, 595);
    Ok(())
}
