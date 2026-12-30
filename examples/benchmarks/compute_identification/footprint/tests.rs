// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;

const EXAMPLE: &str = include_str!("example.tsv");

#[test]
fn prior_preserves_fixed_time_and_uses_composition_once() {
    let data = data::parse(EXAMPLE).unwrap();
    let family = data.values().next().unwrap();
    let rows = evaluate(family).unwrap();
    assert_eq!(rows[0].variant, "candidate");
    assert!(rows[0].probe);
    assert_eq!(rows[0].measured, None);
    assert_eq!(rows[1].estimates[..2], [150., 250.]);
    assert!(rows[1].estimates[2] > 250. && rows[1].estimates[2] < 300.);
    assert_eq!(rows[2].estimates, [150., 100., 100.]);
    let (_, scores) = replay(EXAMPLE).unwrap();
    assert!(scores.contains("\tprior\t2\t"));
    assert!(scores.contains("\tsmaller\t0\n"));
}

#[test]
fn held_out_targets_and_input_order_do_not_change_predictions() {
    let changed = EXAMPLE.replace("\t105\n", "\t10000\n");
    let before = data::parse(EXAMPLE).unwrap();
    let after = data::parse(&changed).unwrap();
    let a = evaluate(before.values().next().unwrap()).unwrap();
    let b = evaluate(after.values().next().unwrap()).unwrap();
    assert_ne!(a[2].measured, b[2].measured);
    for (p, q) in a.iter().zip(&b) {
        assert_eq!(p.estimates, q.estimates);
    }
    let reversed = EXAMPLE.lines().take(1).chain(
        EXAMPLE
            .lines()
            .skip(1)
            .collect::<Vec<_>>()
            .into_iter()
            .rev(),
    );
    assert_eq!(
        replay(EXAMPLE).unwrap(),
        replay(&reversed.collect::<Vec<_>>().join("\n")).unwrap()
    );
}

#[test]
fn no_cross_family_fit_or_transfer() {
    let mut input = EXAMPLE.to_string();
    for line in EXAMPLE.lines().skip(1).filter(|s| !s.contains("\tfit\t")) {
        writeln!(input, "{}", line.replace("\tcompiler\t", "\tother\t")).unwrap();
    }
    let data = data::parse(&input).unwrap();
    let (a, b) = (
        data.first_key_value().unwrap().1,
        data.last_key_value().unwrap().1,
    );
    assert_ne!(
        evaluate(a).unwrap()[1].estimates[2],
        evaluate(b).unwrap()[1].estimates[2]
    );
    let (header, sample) = EXAMPLE.split_once('\n').unwrap();
    for column in ["card", "compiler", "fp32", "grid", "stage", "fixed"] {
        let other = sample.replacen(column, "other", 1);
        let mixed = format!("{header}\n{other}");
        assert!(data::parse(&mixed).is_ok());
        assert!(replay(&mixed).is_err());
    }
}

#[test]
fn rejects_unknown_layout_bad_counts_and_non_finite_times() {
    for (old, new) in [
        ("\tfit\t", "\tanchor\t"),
        ("\tfit\t", "\tother\t"),
        ("\tanchor\t", "\tfit\t"),
        ("\tbase\t", "\tmix\t"),
        ("\t4096\t", "\t4095\t"),
        ("\t32\t", "\t64\t"),
        ("\t64\t", "\t1\t"),
        ("\t8\t", "\t0\t"),
        ("\t100\t", "\t0\t"),
        ("\t40\t", "\t101\t"),
        ("\t50\t", "\t49\t"),
        ("\t150\n", "\t50\n"),
        ("\t175\n", "\tNaN\n"),
        ("\t300\n", "\tinf\n"),
        ("\t-\n", "\t300\n"),
    ] {
        assert!(replay(&EXAMPLE.replacen(old, new, 1)).is_err(), "{old}");
    }
}

#[test]
fn model_rejects_noncomparable_work() {
    let work = [1.; 8];
    let layout = [1.; 6];
    let unsupported = stage_footprint::apply(&work, &work, &layout, &layout, 10., 0., false);
    assert_eq!(unsupported.unwrap(), (-1., [0.; 32], true));
}

#[test]
fn forecast_only_does_not_score_or_fit_and_ties_keep_the_anchor() {
    let filtered = EXAMPLE
        .lines()
        .filter(|line| !line.contains("\tholdout\t") && !line.contains("\tfit\t"))
        .collect::<Vec<_>>()
        .join("\n");
    let (rows, scores) = replay(&filtered).unwrap();
    assert_eq!(scores.lines().count(), 1);
    assert!(rows.contains("\tcandidate\t150\t150\t150\ttrue\t-"));
    let (_, scores) = replay(EXAMPLE).unwrap();
    assert!(scores.lines().nth(1).unwrap().contains("\tbase\t"));
}

fn traffic_sample() -> String {
    let mut rows = EXAMPLE.lines();
    let mut input = format!("{}\t{}\n", rows.next().unwrap(), data::TRAFFIC);
    for (line, extra) in rows.zip([
        "1\t4\t16\t16\t1",
        "1\t4\t8\t8\t1",
        "0\t0\t8\t8\t0",
        "2\t8\t16\t16\t2",
        "1\t4\t0\t500\t0",
    ]) {
        writeln!(input, "{line}\t{extra}").unwrap();
    }
    input
}

#[test]
fn reject_inconsistent_traffic_and_probe_spill_cliffs() {
    let input = traffic_sample();
    let (rows, _) = replay(&input).unwrap();
    assert!(rows.contains("\tcandidate\t150\t150\t150\ttrue\t-\tprior"));
    let data = data::parse(&input).unwrap();
    let predictions = evaluate(data.values().next().unwrap()).unwrap();
    let large = &predictions[1];
    assert_eq!(large.correction, "traffic");
    assert!(large.estimates[2] > large.estimates[1]);
    for bad in [
        "1\t4\t0\t500\t0",
        "3\t4\t8\t8\t1",
        "1\t4\t8\t8\t2",
        "1\t0\t8\t8\t1",
        "1\t4\t8",
    ] {
        assert!(replay(&input.replace("1\t4\t8\t8\t1", bad)).is_err());
    }
}

#[test]
fn traffic_ignores_proportional_growth_and_rejects_new_spill_regimes() {
    let anchor = [100., 4., 2., 8., 0., 0., 2.];
    let mut candidate = anchor.map(|x| x * 2.);
    let estimate = |c: &[f64; 7]| stage_local_traffic::apply(c, &anchor).unwrap();
    assert_eq!(estimate(&candidate), ([0.; 32], true));
    candidate[4] = 676.;
    candidate[5] = 532.;
    assert_eq!(estimate(&candidate), ([0.; 32], false));
    candidate[4] = -1.;
    assert_eq!(estimate(&candidate), ([0.; 32], false));
}

fn paired_grids(example: &str) -> (String, String) {
    let pair = example
        .lines()
        .filter(|s| {
            s.starts_with("device\t") || s.contains("\tbase\t") || s.contains("\tsmaller\t")
        })
        .collect::<Vec<_>>()
        .join("\n");
    let target = pair.replace("\t150\n", "\t350\n");
    let reference = pair
        .replace("\t4096\t", "\t2048\t")
        .replace("\tholdout\t", "\tfit\t");
    (target, reference)
}

#[test]
fn grid_transfer_uses_only_reference_fit_and_controls() {
    let (target, reference) = paired_grids(EXAMPLE);
    let report = grid::replay(&target, &reference).unwrap();
    let line = report.lines().nth(1).unwrap();
    let cols = line.split('\t').collect::<Vec<_>>();
    assert_eq!(cols[6..10], ["base", "smaller", "2048", "4096"]);
    // One 50 ns fixed component. The control's variable cost triples
    // and the number of blocks doubles against 55 ns of variable work.
    for (s, expected) in cols[10..13].iter().zip([215., 160., 105.]) {
        assert!((s.parse::<f64>().unwrap() - expected).abs() < 1e-9);
    }
    let unseen = target
        .replace("holdout", "forecast")
        .replace("\t105", "\t-");
    let forecast = grid::replay(&unseen, &reference).unwrap();
    assert_eq!(forecast, report.replace("\t105\n", "\t-\n"));
    let smaller_grid = target.replace("\t4096\t", "\t1024\t");
    let lower = grid::replay(&smaller_grid, &reference).unwrap();
    let fields: Vec<_> = lower.lines().nth(1).unwrap().split('\t').collect();
    assert_eq!(cols[10], fields[10]);
    assert!((fields[11].parse::<f64>().unwrap() - 77.5).abs() < 1e-9);
}

#[test]
fn grid_transfer_rejects_unmatched_builds_and_reserved_labels() {
    let (target, reference) = paired_grids(EXAMPLE);
    for (from, to) in [
        ("\tbase\t", "\tother\t"),
        ("\tsmaller\t", "\tunknown\t"),
        ("\tfit\t", "\tholdout\t"),
        ("\t2048\t", "\t4096\t"),
        ("\t128\t", "\t129\t"),
        ("\t64\t", "\t65\t"),
        ("\t32\t", "\t64\t"),
        ("card\tcompiler\t", "card\tother\t"),
        ("\t20\t10\t", "\t19\t11\t"),
        ("\t50\t105", "\t49\t105"),
    ] {
        let changed = reference.replace(from, to);
        assert_ne!(changed, reference);
        assert!(grid::replay(&target, &changed).is_err(), "{from}");
    }
    let bad = reference.replacen("\t2048\t", "\t1024\t", 1);
    assert!(grid::replay(&target, &bad).is_err());
    assert!(grid::replay(&target, &target).is_err());
    let (target, reference) = paired_grids(&traffic_sample());
    grid::replay(&target, &reference).unwrap();
    let changed = reference.replace("0\t0\t8\t8\t0", "0\t0\t7\t8\t0");
    assert!(grid::replay(&target, &changed).is_err());
}

#[test]
fn measured_grid_contrast_does_not_extrapolate_spill_coefficients() {
    let input = traffic_sample().replace("0\t0\t8\t8\t0", "0\t0\t8\t500\t0");
    let (target, reference) = paired_grids(&input);
    // The new spill regime cannot train a local correction.
    assert!(replay(&input.replace("\tsmaller\tholdout\t", "\tsmaller\tfit\t")).is_err());
    // The same binary was actually timed on the reference grid.
    let report = grid::replay(&target, &reference).unwrap();
    let ratio = report.lines().nth(1).unwrap().split('\t').nth(10).unwrap();
    assert!((ratio.parse::<f64>().unwrap() - 105.).abs() < 1e-10);
}

fn in_series(a: &str, b: &str) -> String {
    let more = b
        .lines()
        .skip(1)
        .map(|line| line.replace("\tstage\t", "\treverse\t"))
        .collect::<Vec<_>>()
        .join("\n");
    format!("{}\n{more}\n", a.trim_end())
}

#[test]
fn serial_ranking_excludes_incompatible_stage_minima() {
    let reversed = EXAMPLE
        .replace("\tsmaller\t", "\tpending\t")
        .replace("\tlarger\t", "\tsmaller\t")
        .replace("\tpending\t", "\tlarger\t");
    let input = in_series(EXAMPLE, &reversed);
    let rows = reports(&input, None, true).unwrap().serial.unwrap();
    // Choosing the smaller image independently in both stages would predict 200.
    // Those two images never occur together. A tie with the anchor keeps it first.
    assert!(rows.contains("prior\t1\tbase\t300\t300\t0\t-\t-"));
    assert!(rows.contains("prior\t2\tcandidate\t300\t-\t1\t-\t-"));
    assert!(rows.contains("prior\t4\tsmaller\t350\t405\t3\t-\t-"));
    assert_eq!(rows.lines().count(), 9);
    assert!(reports(&input, None, false).unwrap().serial.is_none());
}

#[test]
fn serial_probe_order_preserves_unseen_target_labels() {
    let (target, reference) = paired_grids(EXAMPLE);
    let input = in_series(&target, &target);
    let reference = in_series(&reference, &reference);
    let ranked = |s: &str| reports(s, Some(&reference), true).unwrap().serial.unwrap();
    let first = ranked(&input);
    assert!(first.contains("ratio\t1\tsmaller\t430\t210\t1\t210\t0"));
    assert!(first.contains("ratio\t2\tbase\t700\t700\t1\t210\t0"));
    let changed = ranked(&input.replace("\t105\n", "\t500\n"));
    let order = |s: &str| {
        s.lines()
            .skip(1)
            .map(|line| line.split('\t').take(4).collect::<Vec<_>>().join("\t"))
            .collect::<Vec<_>>()
    };
    assert_eq!(order(&first), order(&changed));
    assert!(changed.contains("ratio\t1\tsmaller\t430\t1000\t1\t700\t0"));
}

#[test]
fn serial_ranking_requires_a_complete_common_deployment() {
    let change = EXAMPLE.replace("\tsmaller\t", "\tnew\t");
    let skew = EXAMPLE.replace("\tholdout\t", "\tfit\t");
    let input = in_series(EXAMPLE, EXAMPLE);
    for invalid in [
        in_series(EXAMPLE, &change),
        in_series(EXAMPLE, &skew),
        in_series(EXAMPLE, &EXAMPLE.replace("card\t", "alt\t")),
        input.replace("\treverse\tfixed\t", "\tstage\ttwice\t"),
        input.replace("\t150\n", "\t1e308\n"),
    ] {
        assert!(reports(&invalid, None, true).is_err());
    }
}
