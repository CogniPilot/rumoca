// SPDX-License-Identifier: Apache-2.0
//! Bind measured product sites to checked Solve refinements of this same DAE.
//! Only the selected pair reaches the renderer. The external verifier must
//! re-link it and compare its actual costs and hashes against the declaration.
use super::{
    CompilationResult, EmissionPolicy, GalecInput, GalecOptions, TargetManifest,
    galec_projection_error, solve_refinement_error,
};
use anyhow::{Result, ensure};
use rumoca_compile::codegen::targets::{
    ProductGraph, ProductImplementation as Kind, ProductLink, ProductMeasurement,
    ProductOptimization,
};
use rumoca_ir_galec::package::ProductChoice;
use rumoca_phase_galec::{AlgorithmCodeProjections as Pair, ProductOperation, ProductSite};
use rumoca_phase_schedule::{
    embedded::{Footprint, Limits},
    layout::{Region, Variant},
    measured::{self, Linked},
};
use rumoca_sim::algorithm_block::RefinedAlgorithmBlock;
use serde_json::{Value, json};

struct Context<'a> {
    result: &'a CompilationResult,
    model: &'a str,
    manifest: &'a TargetManifest,
}

pub(super) struct Projection {
    pub(super) pair: Pair,
    pub(super) production_block: RefinedAlgorithmBlock,
    pub(super) reference_block: RefinedAlgorithmBlock,
    sites: Vec<ProductSite>,
    reference: String,
    solve: String,
}

impl Context<'_> {
    // During replay the catalog, current row and winner coexist. Keep the
    // paired Solve projections off the CLI optimizer's stack across moves.
    fn lower(&self, choices: &[Kind]) -> Result<Box<Projection>> {
        let target = self.manifest.name.as_deref().unwrap_or("custom");
        let options = GalecOptions {
            emission_policy: EmissionPolicy {
                tile_contractions: true,
                ..EmissionPolicy::reviewable()
            },
            ..GalecOptions::default()
        };
        let implementations: Vec<_> = choices
            .iter()
            .map(|k| match k {
                Kind::Portable => ProductChoice::Portable,
                Kind::Scalar => ProductChoice::Scalar,
                Kind::Tiled => ProductChoice::Tiled,
            })
            .collect();
        let (pair, sites) = Pair::lower_products(
            &GalecInput::new(&self.result.dae, self.model),
            &options,
            &implementations,
        )
        .map_err(|errors| galec_projection_error(self.result, errors, target))?;
        ensure!(
            !sites.is_empty(),
            "no eligible straight-line product graph for {}",
            self.model
        );
        ensure!(
            choices.is_empty() || choices.len() == sites.len(),
            "wrong product graph choice count"
        );
        let profile = self.manifest.algorithm_block_profile()?;
        let refine = |package| {
            rumoca_sim::algorithm_block::lower_algorithm_block(package, profile)
                .map_err(|error| solve_refinement_error(self.result, &error, target))
        };
        let production_block = refine(pair.production())?;
        let reference_block = refine(pair.reference())?;
        Ok(Box::new(Projection {
            reference: reference_block.digest()?.to_string(),
            solve: production_block.digest()?.to_string(),
            production_block,
            reference_block,
            pair,
            sites,
        }))
    }
}

fn variants(site: &ProductSite) -> Vec<Kind> {
    let mut kinds = vec![Kind::Portable];
    if site.scalar {
        kinds.push(Kind::Scalar);
    }
    if site.tiled {
        kinds.push(Kind::Tiled);
    }
    kinds
}

// Current sites all consume and publish the same dense ABI. Layout zero
// therefore has no priced conversions. Repeated operands remain distinct.
fn regions(sites: &[ProductSite], prices: &[ProductMeasurement]) -> Result<Vec<Region>> {
    let mut graph = Vec::new();
    let mut count = 0;
    for site in sites {
        let inputs: Vec<_> = site.inputs.iter().flatten().copied().collect();
        let mut implementations = Vec::new();
        for kind in variants(site) {
            let price = prices
                .iter()
                .find(|p| p.site == site.id && p.implementation == kind)
                .ok_or_else(|| {
                    anyhow::anyhow!(
                        "invalid product graph measurement: missing {} {kind:?}",
                        site.id
                    )
                })?;
            let duration_ns =
                measured::measured_ns(&price.samples_ns).map_err(anyhow::Error::msg)?;
            implementations.push(Variant {
                inputs: vec![0; inputs.len()],
                output: 0,
                duration_ns,
                conversions: Default::default(),
            });
            count += 1;
        }
        graph.push(Region {
            inputs,
            variants: implementations,
        });
    }
    ensure!(
        count == prices.len(),
        "invalid product graph measurement: unknown site or unsupported variant"
    );
    Ok(graph)
}

fn bind(sites: &[ProductSite], link: &ProductLink) -> Result<Linked> {
    ensure!(
        sites.len() == link.choices.len(),
        "wrong linked product graph choice count"
    );
    let choices = sites
        .iter()
        .zip(&link.choices)
        .map(|(site, kind)| {
            variants(site)
                .iter()
                .position(|k| k == kind)
                .ok_or_else(|| anyhow::anyhow!("unsupported {kind:?} at {}", site.id))
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(Linked {
        choices,
        footprint: Footprint {
            flash: link.flash_bytes,
            scratch: link.scratch_bytes,
            nonstack_ram: link.nonstack_ram_bytes,
            stack_bound: Some(link.stack_bound_bytes),
        },
    })
}

fn optimize(
    context: &Context<'_>,
    profile: &ProductOptimization,
) -> Result<(Box<Projection>, Vec<Kind>, Value)> {
    let catalog = context.lower(&[])?;
    ensure!(
        profile.reference_solve_blake3 == catalog.reference,
        "stale reference Solve for {}",
        context.model
    );
    let graph = regions(&catalog.sites, &profile.measurements)?;
    let limits = Limits {
        flash: profile.max_flash_bytes,
        scratch: profile.max_scratch_bytes,
        stack: profile.max_stack_bytes,
        ram: profile.max_ram_bytes,
    };
    let evidence = profile
        .linked
        .iter()
        .map(|link| bind(&catalog.sites, link))
        .collect::<Result<Vec<_>>>()?;
    let decision = measured::choose(&graph, profile.budget, limits, &evidence).map_err(|e| {
        anyhow::anyhow!(
            "product graph {} for {}: {e}",
            profile.profile,
            context.model
        )
    })?;
    // Validate even dominated and infeasible rows. Retain the selected
    // projection itself, never reconstruct it from a coarser policy flag.
    let mut selected = None;
    for (row, link) in evidence.iter().zip(&profile.linked) {
        let actual = context.lower(&link.choices)?;
        ensure!(
            actual.reference == catalog.reference && actual.sites == catalog.sites,
            "product graph changed during lowering"
        );
        ensure!(
            actual.solve == link.solve_blake3,
            "stale linked Solve for {:?}",
            link.choices
        );
        if row.choices == decision.choices {
            selected = Some((actual, link));
        }
    }
    let (projection, link) =
        selected.ok_or_else(|| anyhow::anyhow!("unlinked product graph selection"))?;
    let check = rumoca_phase_schedule::hardware::check_prediction(
        decision.duration_ns,
        &link.observed_step_ns,
    )
    .ok_or_else(|| anyhow::anyhow!("invalid product graph timing evidence"))?;
    let trace = json!({"profile":profile.profile,"duration_ns":decision.duration_ns,
        "observed_ns":check.observed_ns, "relative_error":check.relative_error, "prediction_warning":check.warn,
        "unconstrained_ns":decision.unconstrained_ns,"evaluations":decision.evaluations,
        "complete":decision.complete,"step_sha256":link.step_sha256,"evidence":profile,
        "objective":"minimum predicted ns over feasible linked assignments",
        "resource_status":"declared; requires independent linked replay"});
    Ok((projection, link.choices.clone(), trace))
}

pub(super) fn choose(
    result: &CompilationResult,
    model: &str,
    manifest: &TargetManifest,
    request: &ProductGraph,
) -> Result<Projection> {
    let (product, trace) = choose_with_trace(result, model, manifest, request)?;
    eprintln!("RUMOCA_GRAPH {trace}");
    Ok(*product)
}

fn site_trace(site: &ProductSite) -> Value {
    let mut entry = json!({"id":site.id,"inputs":site.inputs,
        "scalar":site.scalar,"tiled":site.tiled});
    match site.operation {
        ProductOperation::Multiply {
            shape,
            transpose_rhs,
        } => {
            entry["shape"] = json!(shape);
            entry["transpose_rhs"] = json!(transpose_rhs);
        }
        ProductOperation::Add(shape) => {
            entry["shape"] = json!(shape);
            entry["operation"] = json!("add");
        }
        ProductOperation::Subtract(shape) => {
            entry["shape"] = json!(shape);
            entry["operation"] = json!("subtract");
        }
    }
    entry
}

pub(super) fn choose_with_trace(
    result: &CompilationResult,
    model: &str,
    manifest: &TargetManifest,
    request: &ProductGraph,
) -> Result<(Box<Projection>, Value)> {
    let context = Context {
        result,
        model,
        manifest,
    };
    let (product, choices, mut trace) = match request {
        ProductGraph::Probe { choices } => {
            let product = context.lower(choices)?;
            let plan = if choices.is_empty() {
                vec![Kind::Portable; product.sites.len()]
            } else {
                choices.clone()
            };
            (product, plan, json!({"mode":"probe"}))
        }
        ProductGraph::Optimize(profile) => optimize(&context, profile)?,
    };
    trace["mode"] = json!(match request {
        ProductGraph::Probe { .. } => "probe",
        ProductGraph::Optimize(_) => "optimize",
    });
    trace["workspace"] = json!(if product.production_block.workspace().compact() {
        "compact"
    } else {
        "portable"
    });
    trace["layout"] = json!("dense");
    trace["model"] = json!(model);
    trace["solve_blake3"] = json!(product.solve);
    trace["reference_solve_blake3"] = json!(product.reference);
    trace["choices"] = json!(product.pair.production().product_choices());
    ensure!(
        trace["choices"] == json!(choices),
        "issued graph choices disagree with selected plan"
    );
    trace["sites"] = Value::Array(product.sites.iter().map(site_trace).collect());
    Ok((product, trace))
}
