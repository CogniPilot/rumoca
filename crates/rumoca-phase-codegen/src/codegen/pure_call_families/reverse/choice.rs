// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Select a legal implementation of a typed VJP. Cost a complete invocation
//! at this owner, including its callees, separate from the surrounding graph.

use crate::differentiation::{Costs, Policy};
use crate::errors::CodegenError;
use rumoca_ir_solve as solve;
use rumoca_phase_schedule::differentiation::{Candidates, Estimate, Plan, Product};
use std::sync::OnceLock;

pub(super) struct Choice {
    policy: Policy,
    directional_work: OnceLock<Vec<u64>>,
}

impl Choice {
    pub(super) fn new(policy: &Policy, symbols: &[u32]) -> Result<Self, CodegenError> {
        policy.validate()?;
        for cost in &policy.costs {
            if symbols.get(cost.family as usize) != Some(&cost.family) {
                return Err(CodegenError::template(format!(
                    "differentiation costs name an unretained family {}",
                    cost.family
                )));
            }
        }
        Ok(Self {
            policy: policy.clone(),
            directional_work: OnceLock::new(),
        })
    }

    pub(super) fn paired_tangents(&self) -> bool {
        self.policy.paired_tangents
    }

    pub(super) fn select(
        &self,
        table: &solve::SolvePureCallTable,
        owner: &solve::SolvePureCallOwner,
        forward_available: bool,
    ) -> Result<Plan, CodegenError> {
        let id = owner.id().index();
        let measured = self.policy.costs.iter().find(|c| c.family == id).copied();
        if self.policy.max_workspace_bytes.is_some() && measured.is_none() {
            return Err(CodegenError::template(format!(
                "no differentiation workspace costs for family {id}"
            )));
        }
        let mut candidates =
            measured.map_or_else(|| self.static_costs(table, owner), Costs::candidates);
        if owner.directional().is_none() || !forward_available {
            candidates.forward = None;
        }
        if owner.reverse().is_none() {
            candidates.reverse = None;
        }
        let columns = owner
            .inputs()
            .iter()
            .filter(|t| real(t))
            .map(|ty| u64::from(ty.scalar_count()))
            .sum();
        let rows = owner
            .outputs()
            .iter()
            .filter(|o| o.carries_tangent())
            .map(|o| u64::from(o.value_type().scalar_count()))
            .sum();
        candidates
            .select(
                Product::Vjp,
                columns,
                rows,
                self.policy.max_workspace_bytes.unwrap_or(u64::MAX),
                self.policy.mode.forced(),
            )
            .ok_or_else(|| {
                CodegenError::template(format!(
                    "no legal {:?} pullback for family {id} within the requested workspace",
                    self.policy.mode,
                ))
            })
    }

    fn static_costs(
        &self,
        table: &solve::SolvePureCallTable,
        owner: &solve::SolvePureCallOwner,
    ) -> Candidates {
        // Count scalar results and the final seed contractions. These are
        // relative work units, never combined with wall clock measurements.
        let tangents = self
            .directional_work
            .get_or_init(|| directional_work(table));
        let work = tangents[owner.id().index() as usize];
        let dot = owner
            .outputs()
            .iter()
            .filter(|o| o.carries_tangent())
            .map(|o| (2 * u64::from(o.value_type().scalar_count())).saturating_sub(1))
            .sum();
        let shares_primal = owner
            .inputs()
            .iter()
            .any(|t| real(t) && t.dimensions().is_empty());
        Candidates {
            forward: Some(Estimate {
                fixed: if shares_primal { 0 } else { work },
                per_sweep: work.saturating_add(dot),
                peak_bytes: u64::MAX,
            }),
            reverse: owner.reverse().map(|v| Estimate {
                fixed: 0,
                per_sweep: work_units(v.body()),
                peak_bytes: u64::MAX,
            }),
        }
    }
}

fn real(ty: &solve::SolveValueType) -> bool {
    matches!(ty.element_type(), solve::SolveScalarType::Real { .. })
}

fn work_units(body: &solve::TypedProgram) -> u64 {
    body.register_types()
        .iter()
        .map(|ty| u64::from(ty.scalar_count()))
        .sum::<u64>()
        .max(1)
}

fn directional_work(table: &solve::SolvePureCallTable) -> Vec<u64> {
    let mut costs = table
        .owners()
        .iter()
        .map(|owner| owner.directional().map_or(0, |t| work_units(t.body())))
        .collect::<Vec<_>>();
    // The inventory is in caller order, including sites inside regions.
    for site in table.call_site_counts() {
        let caller = site.caller.index() as usize;
        let callee = site.callee.index() as usize;
        let child = costs[callee].saturating_mul(u64::from(site.sites));
        costs[caller] = costs[caller].saturating_add(child);
    }
    costs
}
