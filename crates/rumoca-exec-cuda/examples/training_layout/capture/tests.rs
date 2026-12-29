// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use crate::training_cost::{MemoryBasis, actor::Actor};
use std::fmt::Write;

const PORTS: Ports = Ports {
    goals: 17,
    latent: 2,
    history: 10,
};

fn record() -> Record {
    Record {
        sample: Measurement {
            deployment: "test".into(),
            memory_basis: MemoryBasis::Process,
            horizon: 3,
            worlds: 8,
            resident_bytes: 1_000_000,
            elapsed_ns: 2_000,
            schedule: BTreeMap::from([("cache_products".into(), 1)]),
        },
        actor: Actor {
            actor_hidden: vec![5, 9],
            ports: PORTS,
        },
        outcomes: vec![String::new(); 3],
    }
}

fn launches(net: &Network, mask: u64) -> Result<String> {
    let mut text = String::new();
    for option in [
        "--probe-updates",
        "3",
        "--cache-products",
        "--record-execution",
        "--worlds=8",
        "--recompute-mask",
        &mask.to_string(),
    ] {
        writeln!(text, "arg\t{option}")?;
    }
    let mut node = 0;
    let mut launch = |role: &str, name: &str, blocks: u32, ns: u32| -> Result<()> {
        node += 1;
        let graph = if role == "forward" { 1 } else { 2 };
        writeln!(
            text,
            "device\t{role}\t{graph}\t{node}\t{name}\t{blocks}\t4\t2\t6\t{}",
            2 * ns
        )?;
        Ok(())
    };
    launch("forward", "carry_inputs", 8, 3)?;
    for l in &net.hidden {
        if l.splice {
            launch("forward", "gemm", 8, 2)?;
            launch("forward", "fit_product_checkpoint", 4, 3)?;
            launch("forward", "fit_activate", 4, 4)?;
            launch("forward", "fit_slice", 20, 3)?;
        }
        launch("forward", "gemm", 8, 30)?;
        launch("forward", "split_reduce", 8, 3)?;
        let duration = if mask & l.bit() == 0 { 8 } else { 5 };
        launch("forward", "fit_hidden_record", 8, duration)?;
    }
    launch("forward", "gemm", 8, 7)?;
    launch("forward", "fit_activate", 8, 7)?;
    launch("forward", "carry_slot", 8, 5)?;
    let source = if mask & net.starts == 0 { 3 } else { 20 };
    launch("reverse", "carry_recompute", 8, source)?;
    for l in &net.hidden {
        if l.splice {
            launch("reverse", "fit_product_checkpoint", 4, 1)?;
            launch("reverse", "fit_activate", 4, 1)?;
        }
        if mask & l.bit() != 0 {
            if l.splice {
                launch("reverse", "fit_slice", 20, 9)?;
            }
            launch("reverse", "gemm", 8, 26)?;
            launch("reverse", "split_reduce", 8, 2)?;
            launch("reverse", "fit_hidden_record", 8, 4)?;
        } else if mask & (l.bit() << 1) != 0 {
            launch("reverse", "fit_product_checkpoint", 2 * l.output, 6)?;
            launch("reverse", "fit_hidden_predict", 8, 7)?;
        }
    }
    launch("reverse", "fit_normalize", 8, 3)?;
    Ok(text)
}

fn observe(net: &Network, mask: u64, text: &str, run: &Record) -> Result<Observation> {
    let trace = Trace::parse(text, run, mask)?;
    let released: u64 = net
        .hidden
        .iter()
        .filter(|l| l.bit() & mask != 0)
        .map(|l| l.persistent_bytes)
        .sum();
    let measured = run.sample.resident_bytes - released + mask + 8;
    reader::observe(&trace, net, PORTS, mask, 8, measured)
}

fn fixture() -> Result<Table<Shape>> {
    let run = record();
    let net = Network::new(PORTS, &run.actor.actor_hidden, 8, 3)?;
    assert_eq!(net.masks, [0, 27, 9, 18]);
    let mut series = Series::new();
    for &mask in &net.masks {
        let trace = launches(&net, mask)?;
        series.insert(mask, observe(&net, mask, &trace, &run)?);
    }
    let table = price(net, series, "device".into(), run.sample)?;
    Ok(toml::from_str(&toml::to_string(&table)?)?)
}

#[test]
fn topology_prices_include_split_gemms_and_only_real_boundaries() -> Result<()> {
    let decoded = fixture()?;
    Network::validate(&record().actor, &decoded)?;
    assert_eq!(decoded.source_ns, 17);
    assert_eq!(decoded.allowance_bytes, 35);
    for l in &decoded.layers {
        assert_eq!(l.keep_ns, 41);
        assert_eq!(l.replay_ns, if l.index == 3 { 79 } else { 70 });
        assert_eq!(l.restore_ns, if l.index % 3 == 0 { 13 } else { 0 });
        assert_eq!(l.persistent_bytes, 16 * (u64::from(l.output) * 2 + 12));
    }
    Ok(())
}

#[test]
fn imported_prices_require_the_same_stack_storage_and_ports() -> Result<()> {
    let actor = record().actor;
    let prices = fixture()?;
    let reject = |change: fn(&mut Table<Shape>)| {
        let mut table = prices.clone();
        change(&mut table);
        assert!(Network::validate(&actor, &table).is_err());
    };
    reject(|p| p.shape = None);
    reject(|p| p.shape.as_mut().unwrap().goals += 1);
    reject(|p| p.shape.as_mut().unwrap().decoder.swap(0, 1));
    reject(|p| p.layers.clear());
    reject(|p| p.layers[2].index = 2);
    reject(|p| p.layers[2].source = p.layers[1].source);
    reject(|p| p.layers[1].output += 1);
    reject(|p| p.layers[0].input += 1);
    reject(|p| p.layers[0].persistent_bytes -= 1);
    reject(|p| p.layers[0].restore_ns = 0);
    reject(|p| p.layers[1].restore_ns = 10);
    reject(|p| p.horizon += 1);
    reject(|p| p.worlds += 1);
    Ok(())
}

#[test]
fn actor_ports_are_compatible_with_legacy_measurements_and_checked() -> Result<()> {
    let legacy: Actor = toml::from_str("actor_hidden = [5,9]")?;
    assert_eq!(legacy.ports, Ports::carry());
    assert_eq!(toml::from_str::<Actor>(&toml::to_string(&legacy)?)?, legacy);
    assert!(toml::from_str::<Actor>("actor_hidden=[5,9]\n[ports]\nhistory=8").is_err());
    assert_eq!(Network::new(PORTS, &[1], 1, 1)?.masks, [0, 5]);
    assert!(Network::new(PORTS, &[5; 32], 8, 2).is_err());
    assert!(Network::new(PORTS, &[5], u32::MAX, u32::MAX).is_err());
    assert!(
        Network::new(
            Ports {
                history: u32::MAX,
                ..PORTS
            },
            &[5],
            1,
            1
        )
        .is_err()
    );
    let mut altered = record();
    altered.actor.ports.goals += 1;
    assert!(altered.check(&record()).is_err());
    Ok(())
}

#[test]
fn malformed_timing_shape_and_schedule_are_rejected() -> Result<()> {
    let run = record();
    let net = Network::new(PORTS, &run.actor.actor_hidden, 8, 3)?;
    let rows = launches(&net, 18)?;
    for (expected, invalid) in [
        ("--worlds=8", "--worlds=9"),
        ("arg\t18", "arg\t9"),
        ("--cache-products", "--no-cache"),
        ("device", "other"),
        ("\t2\t6\t", "\t4\t6\t"),
        ("\t2\t6\t", "\t2\t8\t"),
        ("fit_hidden_predict", "fit_hidden_record"),
        ("fit_slice\t20", "fit_slice\t21"),
        ("fit_activate\t4", "fit_activate\t8"),
        ("fit_hidden_record\t8", "fit_hidden_record\t7"),
        ("carry_slot", "carry_inputs"),
        ("split_reduce", "fit_unknown"),
    ] {
        let corrupted = rows.replacen(expected, invalid, 1);
        assert!(
            observe(&net, 18, &corrupted, &run).is_err(),
            "accepted {invalid}"
        );
    }
    let mut altered = record();
    altered.sample.elapsed_ns = 25;
    assert!(observe(&net, 18, &rows, &altered).is_err());
    altered.sample.schedule.insert("other".into(), 1);
    assert!(altered.check(&run).is_err());
    let mut altered = record();
    altered.outcomes[1] = "different".into();
    assert!(altered.check(&run).is_err());
    Ok(())
}

#[test]
fn warm_duration_rate_and_finite_training_values_are_checked() -> Result<()> {
    let run = record();
    let log = "update\tseconds\tsteps_per_s\treward\tterminations\tactive\tpolicy_loss\tcritic_loss\n\
        1\t0.1\t240\t0.9\t1\t23\t2.4\t0.8\n\
        2\t0.000001\t24000000\t0.9\t1\t23\t2.4\t0.8\n\
        3\t0.000003\t8000000\t0.9\t1\t23\t2.4\t0.8\n";
    assert_eq!(record::log(&run.sample, log)?.len(), 3);
    for (a, b) in [
        ("0.1\t240", "NaN\t240"),
        ("0.000001", "0.000002"),
        ("0.9", "inf"),
        ("3\t0.000003", "4\t0.000003"),
        ("0.000003\t8000000", "0.000004\t6000000"),
    ] {
        assert!(record::log(&run.sample, &log.replacen(a, b, 1)).is_err());
    }
    Ok(())
}
