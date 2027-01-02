// SPDX-License-Identifier: Apache-2.0
use super::*;
use rumoca_compile::codegen::targets::{
    ProductGraph, ProductImplementation as Kind, ProductLink, ProductMeasurement,
    ProductOptimization,
};
use rumoca_ir_galec::package::ProductChoice::{Portable, Scalar};
use rumoca_phase_galec::AlgorithmCodeProjections;

// Each helper has two ordered products. A second call to the first helper
// must reuse its specialization and leave every later site index unchanged.
fn compile_helpers(count: usize) -> CompilationResult {
    let mut source = String::from("within;\n");
    let mut outputs = String::new();
    let mut calls = String::new();
    for i in 0..count {
        source.push_str(&format!(
            r#"
function pair{i}
  input Real A[3,3];
  input Real B[3,3];
  output Real C[3,3];
protected
  Real X[3,3];
algorithm
  X := A * B;
  C := X * X;
  annotation(Inline=false);
end pair{i};
"#
        ));
        outputs.push_str(&format!(
            "  output Real C{i}[3,3](each start=0.0, each fixed=true);\n"
        ));
        calls.push_str(&format!("    C{i} := pair{i}(A,B);\n"));
    }
    source.push_str(&format!(
        r#"
block ProductHelpers
  parameter Real samplePeriod = 0.01;
  input Real A[3,3];
  input Real B[3,3];
  output Real D[3,3](each start=0.0, each fixed=true);
{outputs}
algorithm
  when sample(0.0, samplePeriod) then
    D := pair0(B,A);
{calls}
  end when;
end ProductHelpers;
"#
    ));
    Compiler::new()
        .model("ProductHelpers")
        .compile_str(&source, "ProductHelpers.mo")
        .unwrap()
}

#[test]
fn product_helpers_share_one_ordered_inventory_and_local_dependencies() {
    let result = compile_helpers(2);
    let input = GalecInput::new(&result.dae, "ProductHelpers");
    let lower = |choices: &[rumoca_ir_galec::package::ProductChoice]| {
        AlgorithmCodeProjections::lower_products(&input, &GalecOptions::default(), choices)
    };
    let (base, sites) = lower(&[]).unwrap();
    assert_eq!(sites.len(), 4);
    let ids: std::collections::BTreeSet<_> = sites.iter().map(|s| &s.id).collect();
    assert_eq!(ids.len(), sites.len());
    for start in [0, 2] {
        assert_eq!(sites[start].inputs, [None, None]);
        assert_eq!(sites[start + 1].inputs, [Some(start), Some(start)]);
    }
    let choices = [Portable, Portable, Scalar, Portable];
    let (pair, replay) = lower(&choices).unwrap();
    assert_eq!(sites, replay);
    assert_eq!(pair.production().product_choices(), choices);
    let profile = TargetBundle::builtin("galec-production")
        .unwrap()
        .parse_manifest()
        .unwrap()
        .algorithm_block_profile()
        .unwrap();
    let digest = |package| {
        rumoca_sim::algorithm_block::lower_algorithm_block(package, profile)
            .unwrap()
            .digest()
            .unwrap()
    };
    assert_ne!(digest(base.production()), digest(pair.production()));
    assert_eq!(digest(base.reference()), digest(pair.reference()));
    assert!(lower(&choices[..3]).is_err());
    assert!(lower(&[Portable; 5]).is_err());
}

#[test]
fn product_helpers_enforce_the_global_site_limit() {
    let discover = |count| {
        let result = compile_helpers(count);
        AlgorithmCodeProjections::lower_products(
            &GalecInput::new(&result.dae, "ProductHelpers"),
            &GalecOptions::default(),
            &[],
        )
    };
    assert_eq!(discover(4).unwrap().1.len(), 8);
    let error = discover(5).unwrap_err();
    assert!(error[0].to_string().contains("at most 8 product sites"));
}

#[test]
fn product_helpers_preserve_first_term_negative_zero_through_a_fold_copy() {
    use rumoca_eval_galec::{Evaluator, IntegerDomain, Value};

    let source = r#"
within;
function foldedProduct
  input Real A[3,3];
  input Real B[3,3];
  output Real C[3,3];
protected
  Real X[3,3];
  Real Z[3,3];
algorithm
  X := A;
  for k in 1:2 loop
    X := X + A;
  end for;
  Z := X;
  C := Z * B;
  annotation(Inline=false);
end foldedProduct;
block SignedZero
  parameter Real samplePeriod = 0.01;
  input Real A[3,3];
  input Real B[3,3];
  output Real C[3,3](each start=0.0, each fixed=true);
algorithm
  when sample(0.0, samplePeriod) then
    C := foldedProduct(A,B);
  end when;
end SignedZero;
"#;
    let manifest = TargetBundle::builtin("galec-production")
        .unwrap()
        .parse_manifest()
        .unwrap();
    let profile = manifest.algorithm_block_profile().unwrap();
    let integer = manifest.integer.unwrap();
    let domain = IntegerDomain::new(integer.minimum, integer.maximum).unwrap();
    let options = GalecOptions {
        emission_policy: EmissionPolicy {
            tile_contractions: true,
            ..EmissionPolicy::reviewable()
        },
        ..GalecOptions::default()
    };
    let matrix = |x| Value::Array(vec![Value::Array(vec![Value::Real(x); 3]); 3]);
    for product in ["Z * B", "B * transpose(Z)"] {
        let result = Compiler::new()
            .model("SignedZero")
            .compile_str(&source.replace("Z * B", product), "SignedZero.mo")
            .unwrap();
        let input = GalecInput::new(&result.dae, "SignedZero");
        let pair = AlgorithmCodeProjections::lower(&input, &options).unwrap();
        let mut evaluator = Evaluator::new(pair.production().checked_block(), domain).unwrap();
        evaluator.startup().unwrap();
        evaluator.set_state("A", matrix(-0.0)).unwrap();
        evaluator.set_state("B", matrix(1.0)).unwrap();
        evaluator.do_step().unwrap();
        let Value::Array(rows) = evaluator.state("C").unwrap() else {
            panic!("expected matrix");
        };
        assert_eq!(rows.len(), 3);
        for row in rows {
            let Value::Array(cells) = row else {
                panic!("expected row");
            };
            assert_eq!(cells.len(), 3);
            for cell in cells {
                assert!(
                    matches!(cell, Value::Real(x) if x.to_bits() == (-0.0_f64).to_bits()),
                    "{product}: {cell:?}"
                );
            }
        }
        let digest = |package| {
            rumoca_sim::algorithm_block::lower_algorithm_block(package, profile)
                .unwrap()
                .digest()
                .unwrap()
        };
        assert_eq!(
            digest(pair.production()),
            digest(pair.reference()),
            "{product}"
        );
    }
}

fn bridge_model(expression: &str) -> CompilationResult {
    let source = format!(
        r#"
within;
function connected
  input Real A[3,3];
  input Real B[3,3];
  output Real W[3,3];
protected
  Real P[3,3];
  Real Q[3,3];
algorithm
  P := A * B;
  Q := {expression};
  W := Q * P;
  annotation(Inline=false);
end connected;
block Bridge
  parameter Real samplePeriod = 0.01;
  input Real A[3,3];
  input Real B[3,3];
  output Real W[3,3](each start=0.0, each fixed=true);
algorithm
  when sample(0.0, samplePeriod) then
    W := connected(A,B);
  end when;
end Bridge;
"#
    );
    Compiler::new()
        .model("Bridge")
        .compile_str(&source, "Bridge.mo")
        .unwrap()
}

fn check_bridge_arithmetic(pair: &AlgorithmCodeProjections, operation: &str) {
    use rumoca_eval_galec::{Evaluator, IntegerDomain, Value};

    fn matrix(rows: [[i32; 3]; 3]) -> Value {
        Value::Array(
            rows.map(|row| Value::Array(row.map(|v| Value::Real(f64::from(v))).into()))
                .into(),
        )
    }

    // Exact integer controls for (A*B ± A)*(A*B), including the second
    // product's non-adjacent read. No evaluator supplies the expected values.
    let a = matrix([[1, -3, 2], [4, 5, -6], [7, -2, 8]]);
    let b = matrix([[-2, 3, 1], [1, -2, 4], [5, 9, -7]]);
    let expected = matrix(match operation {
        "add" => [
            [-1314, -3317, 2745],
            [2846, 7481, -5797],
            [-4156, -8856, 8288],
        ],
        "subtract" => [
            [-1618, -4071, 3419],
            [3424, 8949, -6941],
            [-4742, -10994, 9814],
        ],
        _ => panic!("unexpected bridge"),
    });
    for package in [pair.reference(), pair.production()] {
        let mut evaluator =
            Evaluator::new(package.checked_block(), IntegerDomain::signed_32()).unwrap();
        evaluator.startup().unwrap();
        let nan = Value::Array(vec![Value::Array(vec![Value::Real(f64::NAN); 3]); 3]);
        evaluator.set_state("A", nan).unwrap();
        evaluator.set_state("B", b.clone()).unwrap();
        evaluator.do_step().unwrap();
        assert!(evaluator.active_signals().is_empty());
        let Value::Array(rows) = evaluator.state("W").unwrap() else {
            panic!("expected matrix");
        };
        assert!(rows.iter().all(|row| matches!(row, Value::Array(cells)
            if cells.iter().all(|v| matches!(v, Value::Real(x) if x.is_nan())))));
        evaluator.set_state("A", a.clone()).unwrap();
        evaluator.do_step().unwrap();
        assert!(evaluator.active_signals().is_empty());
        assert_eq!(evaluator.state("W").unwrap(), &expected);
        assert_eq!(evaluator.state("A").unwrap(), &a);
        assert_eq!(evaluator.state("B").unwrap(), &b);
    }
}

const VARIANTS: [Kind; 3] = [Kind::Portable, Kind::Scalar, Kind::Tiled];
// Exhaustive sums in row-major (first, last) order. The bridge always costs 6.
const COSTS: [u64; 9] = [36, 42, 22, 27, 33, 13, 32, 38, 18];

fn bridge_profile(
    result: &CompilationResult,
    manifest: &TargetManifest,
    operation: &str,
) -> ProductOptimization {
    use serde_json::json;
    let probe = |choices| {
        product_graph::choose_with_trace(
            result,
            "Bridge",
            manifest,
            &ProductGraph::Probe { choices },
        )
        .unwrap()
    };
    let (_, base) = probe(vec![]);
    let sites = base["sites"].as_array().unwrap();
    assert_eq!(sites.len(), 3);
    assert_eq!(sites[0]["inputs"], json!([null, null]));
    assert_eq!(sites[1]["inputs"], json!([0, null]));
    assert_eq!(sites[2]["inputs"], json!([1, 0]));
    assert_eq!(sites[1]["operation"], operation);
    assert_eq!(sites[1]["shape"], json!([3, 3]));
    assert_eq!(sites[1]["scalar"], json!(false));
    assert_eq!(sites[1]["tiled"], json!(false));
    let mut measurements = Vec::new();
    let charges: [&[u64]; 3] = [&[13, 4, 9], &[6], &[17, 23, 3]];
    for (site, prices) in sites.iter().zip(charges) {
        for (implementation, &price) in VARIANTS.into_iter().zip(prices) {
            measurements.push(ProductMeasurement {
                site: site["id"].as_str().unwrap().to_owned(),
                implementation,
                samples_ns: vec![price],
            });
        }
    }
    let mut linked = Vec::new();
    for (i, cost) in COSTS.into_iter().enumerate() {
        let choices = vec![VARIANTS[i / 3], Kind::Portable, VARIANTS[i % 3]];
        let (product, trace) = probe(choices.clone());
        assert_eq!(trace["sites"], base["sites"]);
        assert_eq!(
            trace["reference_solve_blake3"],
            base["reference_solve_blake3"]
        );
        assert_eq!(trace["choices"], json!(choices));
        check_bridge_arithmetic(&product.pair, operation);
        // Only identities are real here. Synthetic durations, step hashes and
        // footprints exercise the graph adapter without claiming a measurement.
        linked.push(ProductLink {
            choices,
            solve_blake3: product.production_block.digest().unwrap().to_string(),
            step_sha256: format!("{i:064x}"),
            observed_step_ns: vec![cost; 5],
            flash_bytes: 100 + i as u64,
            scratch_bytes: 32,
            nonstack_ram_bytes: 80,
            stack_bound_bytes: 16,
        });
    }
    ProductOptimization {
        profile: "synthetic bridge".to_owned(),
        reference_solve_blake3: base["reference_solve_blake3"].as_str().unwrap().to_owned(),
        budget: 512,
        max_flash_bytes: 108,
        max_scratch_bytes: 32,
        max_stack_bytes: 16,
        max_ram_bytes: 96,
        measurements,
        linked,
    }
}

#[test]
fn product_bridge_matches_exhaustive_costs_and_replays_checked_solve() {
    let manifest = TargetBundle::builtin("galec-production")
        .unwrap()
        .parse_manifest()
        .unwrap();
    for (expression, op) in [("P - A", "subtract"), ("P + A", "add")] {
        let result = bridge_model(expression);
        let mut profile = bridge_profile(&result, &manifest, op);
        for cap in [108, 102] {
            profile.max_flash_bytes = cap;
            let (expected, cost) = COSTS
                .into_iter()
                .enumerate()
                .filter(|(i, _)| 100 + *i as u64 <= cap)
                .min_by_key(|(_, cost)| *cost)
                .unwrap();
            let row = &profile.linked[expected];
            let (selected, trace) = product_graph::choose_with_trace(
                &result,
                "Bridge",
                &manifest,
                &ProductGraph::Optimize(profile.clone()),
            )
            .unwrap();
            assert_eq!(trace["choices"], serde_json::json!(row.choices));
            assert_eq!(trace["duration_ns"], cost);
            assert_eq!(trace["unconstrained_ns"], 13);
            assert_eq!(trace["complete"], serde_json::json!(true));
            assert_eq!(trace["step_sha256"], row.step_sha256);
            assert_eq!(
                selected.production_block.digest().unwrap().to_string(),
                row.solve_blake3
            );
            assert_eq!(
                selected.reference_block.digest().unwrap().to_string(),
                profile.reference_solve_blake3
            );
            assert!(
                selected
                    .production_block
                    .refines_package(selected.pair.production())
            );
            check_bridge_arithmetic(&selected.pair, op);
        }
    }
}

#[test]
fn product_bridge_rejects_unpriced_unsupported_exhausted_and_stale_plans() {
    let manifest = TargetBundle::builtin("galec-production")
        .unwrap()
        .parse_manifest()
        .unwrap();
    let result = bridge_model("P - A");
    let reject = |request, message: &str| {
        let Err(err) = product_graph::choose_with_trace(&result, "Bridge", &manifest, &request)
        else {
            panic!("expected rejection: {message}");
        };
        assert!(format!("{err:#}").contains(message), "{err:#}");
    };
    for choice in [Kind::Tiled, Kind::Scalar] {
        reject(
            ProductGraph::Probe {
                choices: vec![Kind::Portable, choice, Kind::Portable],
            },
            "GALEC projection rejected",
        );
    }
    let profile = bridge_profile(&result, &manifest, "subtract");
    let mut stale = profile.clone();
    stale.linked[0].solve_blake3 = "0".repeat(64);
    reject(ProductGraph::Optimize(stale), "stale linked Solve");
    let mut missing = profile.clone();
    missing.measurements.remove(3);
    reject(ProductGraph::Optimize(missing), "missing");
    let mut exhausted = profile.clone();
    exhausted.budget = 1;
    reject(ProductGraph::Optimize(exhausted), "budget");
    let mut infeasible = profile;
    infeasible.max_ram_bytes = 95;
    reject(
        ProductGraph::Optimize(infeasible),
        "no feasible linked assignment",
    );
}

#[test]
fn product_bridge_leaves_independent_or_computed_operands_portable() {
    for expression in ["A + B", "P - transpose(A)"] {
        let result = bridge_model(expression);
        let input = GalecInput::new(&result.dae, "Bridge");
        let options = GalecOptions::default();
        let (pair, sites) =
            AlgorithmCodeProjections::lower_products(&input, &options, &[]).unwrap();
        assert!(sites.is_empty());
        assert!(pair.production().product_choices().is_empty());
        assert!(
            AlgorithmCodeProjections::lower_products(&input, &options, &[Portable; 3]).is_err()
        );
    }
}
