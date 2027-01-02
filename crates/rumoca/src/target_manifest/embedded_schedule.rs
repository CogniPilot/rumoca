// SPDX-License-Identifier: Apache-2.0
//! Bind the declared cost observations to this compilation's checked Solve
//! programs. The cross-build must independently recheck the selected ELF.

use super::{
    CompilationResult, EmissionPolicy, TargetManifest, inline_policy, lower_algorithm_code,
    solve_refinement_error,
};
use anyhow::{Result, ensure};
use rumoca_compile::codegen::targets::{EmbeddedObjective, EmbeddedSchedule};
use rumoca_phase_schedule::embedded::{Footprint, Limits, Objective, select};

pub(super) fn choose<'a>(
    result: &CompilationResult,
    model: &str,
    manifest: &TargetManifest,
    schedule: &'a EmbeddedSchedule,
) -> Result<(EmissionPolicy, &'a str)> {
    let profile = manifest.algorithm_block_profile()?;
    let target = manifest.name.as_deref().unwrap_or("custom");
    let limits = Limits {
        flash: schedule.max_flash_bytes,
        scratch: schedule.max_scratch_bytes,
        stack: schedule.max_stack_bytes,
        ram: schedule.max_ram_bytes,
    };
    let goal = match schedule.objective {
        EmbeddedObjective::Flash => Objective::Flash,
        EmbeddedObjective::Scratch => Objective::Scratch,
        EmbeddedObjective::Stack => Objective::Stack,
        EmbeddedObjective::Ram => Objective::Ram,
        EmbeddedObjective::Preference => Objective::Preference,
    };
    let mut footprints = Vec::new();
    let mut policies = Vec::new();
    for candidate in &schedule.candidates {
        let policy = EmissionPolicy {
            inline: inline_policy(Some(candidate.inline_policy)),
            tile_contractions: candidate.tile_contractions,
            ..EmissionPolicy::reviewable()
        };
        let checked = lower_algorithm_code(result, model, Some(target), policy)?;
        let block = rumoca_sim::algorithm_block::lower_algorithm_block(&checked, profile)
            .map_err(|error| solve_refinement_error(result, &error, target))?;
        let digest = block.digest()?.to_string();
        ensure!(
            candidate.solve_blake3 == digest,
            "stale embedded schedule for {model}, inline {}: expected {}, computed {digest}",
            policy.inline.as_str(),
            candidate.solve_blake3
        );
        policies.push(policy);
        footprints.push(Footprint {
            flash: candidate.flash_bytes,
            scratch: candidate.scratch_bytes,
            nonstack_ram: candidate.nonstack_ram_bytes,
            stack_bound: Some(candidate.stack_bound_bytes),
        });
    }
    let index = select(&footprints, limits, goal).ok_or_else(|| {
        anyhow::anyhow!(
            "no feasible embedded schedule for {model} under {}: limits in bytes {limits:?}, candidates {footprints:?}",
            schedule.profile
        )
    })?;
    Ok((policies[index], &schedule.candidates[index].solve_blake3))
}

/// The packaged projection is lowered alongside its reference. Rebind it to
/// the selected checked digest before the renderer sees either projection.
pub(super) fn check_selection(
    block: &rumoca_sim::algorithm_block::RefinedAlgorithmBlock,
    expected: Option<&str>,
) -> Result<()> {
    if let Some(expected) = expected {
        ensure!(
            block.digest()?.to_string() == expected,
            "executable projection changed after embedded schedule selection"
        );
    }
    Ok(())
}
