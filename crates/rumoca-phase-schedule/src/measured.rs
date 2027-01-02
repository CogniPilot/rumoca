// SPDX-License-Identifier: Apache-2.0
//! Fixed-order serial layouts with measured local costs and linked resource evidence.
//!
//! The caller admits interchangeable implementations and binds every observation
//! to the same target, build, arithmetic and workload. Each choice identifies a
//! particular implementation, including its operand layouts. Equal layouts mean
//! the producer's storage is usable directly. A different layout requires a
//! priced conversion and space for its shared copy in the linked deployment.

#[cfg(test)]
mod tests;

use crate::{calibration, embedded, layout};
use std::collections::BTreeSet;

/// Resource evidence for one complete assignment in region order. Linked code
/// and peak storage can depend on several choices together.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Linked {
    pub choices: Vec<usize>,
    pub footprint: embedded::Footprint,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Decision {
    pub choices: Vec<usize>,
    /// Predicted serial sum of the chosen runs and distinct conversions.
    pub duration_ns: u64,
    /// Layout search transitions plus one transition per region per linked row.
    pub evaluations: usize,
    /// Minimum predicted sum over the supplied graph before resource checks.
    pub unconstrained_ns: u64,
    /// True only when every combination of the supplied variants has a linked
    /// row. Conservatively false even for missing, incompatible combinations.
    pub complete: bool,
}

/// Aggregate positive durations for one exact implementation and shape using
/// the integer median from [`crate::hardware::check_prediction`]. Half
/// nanoseconds round up. Inputs may be warmed observations or components
/// fitted from matched measurements (e.g. factorial means). The caller must
/// distinguish these in the evidence and validate the additive prediction
/// separately. This function neither fits nor extrapolates.
pub fn measured_ns(samples: &[u64]) -> Result<u64, String> {
    if samples.is_empty() || samples.contains(&0) {
        return Err("expected at least one sample and positive nanosecond durations".into());
    }
    Ok(calibration::median(&mut samples.to_vec()))
}

fn validate_prices(regions: &[layout::Region]) -> Result<(), String> {
    for (region, node) in regions.iter().enumerate() {
        for (variant, implementation) in node.variants.iter().enumerate() {
            if implementation.duration_ns == 0 {
                return Err(format!(
                    "region {region} variant {variant} has zero duration"
                ));
            }
            if let Some(target) = implementation
                .conversions
                .iter()
                .find_map(|(&target, &ns)| {
                    (target == implementation.output || ns == 0).then_some(target)
                })
            {
                return Err(format!(
                    "region {region} variant {variant} requires a distinct layout and positive duration for conversion to {target}"
                ));
            }
        }
    }
    Ok(())
}

fn validate_footprint(row: usize, footprint: embedded::Footprint) -> Result<(), String> {
    let stack = footprint
        .stack_bound
        .ok_or_else(|| format!("linked assignment {row} lacks an inclusive stack bound"))?;
    if footprint.flash == 0 || footprint.scratch > footprint.nonstack_ram {
        return Err(format!(
            "invalid footprint for linked assignment {row}: {footprint:?}"
        ));
    }
    if footprint.nonstack_ram.checked_add(stack).is_none() {
        return Err(format!("peak RAM overflow for linked assignment {row}"));
    }
    Ok(())
}

/// Minimize predicted time among the linked assignments that fit all limits.
/// Prefer the dynamic program's winner when feasible, then lexicographic
/// variant order. Validate even unselected rows before issuing a decision.
/// Compare held-out whole-program measurements separately.
pub fn choose(
    regions: &[layout::Region],
    budget: usize,
    limits: embedded::Limits,
    evidence: &[Linked],
) -> Result<Decision, String> {
    if regions.is_empty() || evidence.is_empty() {
        return Err("expected a nonempty graph and linked assignments".into());
    }
    let exhausted = || layout::LayoutError::BudgetExceeded.to_string();
    let replays = regions
        .len()
        .checked_mul(evidence.len())
        .ok_or_else(exhausted)?;
    let remaining = budget.checked_sub(replays).ok_or_else(exhausted)?;
    validate_prices(regions)?;
    let optimum = layout::plan(regions, remaining)
        .map_err(|error| error.to_string())?
        .selection;
    let mut seen = BTreeSet::new();
    let mut best = None;
    for (row, linked) in evidence.iter().enumerate() {
        let choices = linked.choices.as_slice();
        if !seen.insert(choices) {
            return Err(format!("duplicate linked assignment {row}"));
        }
        validate_footprint(row, linked.footprint)?;
        let plan = layout::plan_for(regions, choices)
            .map_err(|error| format!("linked assignment {row}: {error}"))?;
        if linked.footprint.headroom(limits).is_none() {
            continue;
        }
        let rank = (
            plan.selection.duration_ns,
            choices != optimum.choices.as_slice(),
            choices,
        );
        if best.is_none_or(|prior| rank < prior) {
            best = Some(rank);
        }
    }
    let (duration_ns, _, choices) = best.ok_or_else(|| {
        format!(
            "no feasible linked assignment among {} rows under {limits:?}",
            evidence.len()
        )
    })?;
    let count = regions
        .iter()
        .try_fold(1usize, |n, r| n.checked_mul(r.variants.len()));
    Ok(Decision {
        choices: choices.to_vec(),
        duration_ns,
        evaluations: optimum.evaluations + replays,
        unconstrained_ns: optimum.duration_ns,
        complete: count == Some(evidence.len()),
    })
}
