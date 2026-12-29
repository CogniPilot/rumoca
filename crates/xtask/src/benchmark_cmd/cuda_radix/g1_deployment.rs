// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Assemble the same checked split launch policy for replay and pullback checks.
use super::{CallPrecision, NEWTON_TEMPLATES, prepare_resident_target};
use anyhow::{Context, Result, ensure};
use std::{fs, path::Path};
use toml::{Table, Value};

fn deployment_tables(overrides: &Table) -> bool {
    !overrides.is_empty()
        && overrides
            .keys()
            .all(|key| matches!(key.as_str(), "cuda_maps" | "differentiation"))
}

/// The task uses individual device calls without a split physics launch.
pub(super) fn task_policy(target: &Path, deployment: &Path) -> Result<()> {
    let overrides: Table = fs::read_to_string(deployment)?.parse()?;
    ensure!(
        deployment_tables(&overrides)
            && overrides
                .get("cuda_maps")
                .is_none_or(|value| value.as_table().is_some_and(|v| {
                    v.get("pair").is_none_or(|pair| {
                        pair.as_table().is_some_and(|settings| {
                            settings.keys().all(|key| key == "inline_calls")
                        })
                    })
                })),
        "a scalar task can share the call-inlining policy but cannot specify a split launch"
    );
    let path = target.join("target.toml");
    let mut manifest: Table = fs::read_to_string(&path)?.parse()?;
    manifest.extend(overrides);
    fs::write(path, toml::to_string(&manifest)?)?;
    Ok(())
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Program {
    Single,
    Split,
    Tiles,
    Tree,
    Carry,
    CarryAdjoint,
    Adjoint,
}

pub(super) struct Policy<'a> {
    pub(super) program: Program,
    pub(super) integer: Option<&'a str>,
    pub(super) deployment: Option<&'a Path>,
    pub(super) warp_maps: bool,
}

fn append(combined: &mut String, templates: &Path, units: &[&str]) -> Result<()> {
    for unit in units {
        let path = templates.join(format!("pyramid_{unit}.cuh.jinja"));
        combined.push('\n');
        combined.push_str(&fs::read_to_string(&path).with_context(|| path.display().to_string())?);
    }
    Ok(())
}

pub(super) fn stage(
    root: &Path,
    fixture: &Path,
    target: &Path,
    binding: &str,
    args: Policy<'_>,
) -> Result<()> {
    prepare_resident_target(
        root,
        fixture,
        target,
        CallPrecision::Binary32Wide,
        binding,
        &[],
    )?;
    if args.program != Program::Single {
        let entry = target.join(format!("{binding}.jinja"));
        let printer = root.join(
            "crates/rumoca-phase-codegen/src/templates/cuda-ode/batch/resident_pair.cu.jinja",
        );
        let mut combined = fs::read_to_string(&entry)?;
        let templates = root.join(NEWTON_TEMPLATES);
        if args.program != Program::Split {
            let mut units = vec!["operators", "factor", "blocks", "solve"];
            if matches!(args.program, Program::Carry | Program::CarryAdjoint) {
                combined.insert_str(0, &fs::read_to_string(fixture.join("g1_box.cuh.jinja"))?);
            }
            if matches!(args.program, Program::Adjoint | Program::CarryAdjoint) {
                combined.insert_str(
                    0,
                    &fs::read_to_string(fixture.join("g1_sensitivity.cuh.jinja"))?,
                );
            }
            if matches!(
                args.program,
                Program::Tree | Program::Carry | Program::Adjoint | Program::CarryAdjoint
            ) {
                combined.insert_str(0, "{% set project_primal_calls = true %}\n");
                combined.push_str("\n{% set pair_compact_columns = true %}\n");
                units.extend(["tree", "dynamics", "contacts", "assembly"]);
            }
            combined.push_str("\n{% set pair_update_fold = true %}\n");
            combined.push_str("\n{% macro pair_operators(fields,pair_launch) %}\n");
            append(&mut combined, &templates, &units)?;
            combined.push_str("\n{% endmacro %}\n");
        }
        combined.push('\n');
        combined.push_str(&fs::read_to_string(printer)?);
        if matches!(args.program, Program::Adjoint | Program::CarryAdjoint) {
            append(
                &mut combined,
                &templates,
                &["sensitivity", "covector", "frame", "gradient"],
            )?;
            if args.program == Program::Adjoint {
                append(&mut combined, &templates, &["observations"])?;
            }
        }
        if matches!(args.program, Program::Carry | Program::CarryAdjoint) {
            append(&mut combined, &templates, &["box"])?;
        }
        fs::write(entry, combined)?;
    }
    let path = target.join("target.toml");
    let mut manifest: Table = fs::read_to_string(&path)?.parse()?;
    manifest.remove("partials");
    if let Some(policy) = args.integer {
        manifest["specialization"]["integer_deployment"] = Value::String(policy.to_owned());
    }
    manifest.insert("cuda_packed_calls".into(), Value::Boolean(true));
    if let Some(path) = args.deployment {
        let overrides: Table = fs::read_to_string(path)?.parse()?;
        ensure!(
            deployment_tables(&overrides)
                && overrides
                    .get("cuda_maps")
                    .and_then(Value::as_table)
                    .is_some_and(|v| v.contains_key("pair")),
            "ordered split deployment requires [cuda_maps.pair] and accepts [differentiation]"
        );
        manifest.extend(overrides);
    }
    if args.warp_maps {
        manifest.insert(
            "cuda_maps".into(),
            Value::Table(
                "min_points = 16\nwarp_scratch_bytes = 24576\nwarp_local_bytes = 16384".parse()?,
            ),
        );
    }
    let files = manifest["files"].as_array_mut().context("CUDA files")?;
    files.retain(|file| file["path"].as_str() == Some(binding));
    ensure!(files.len() == 1, "expected one CUDA entry");
    fs::write(path, toml::to_string(&manifest)?)?;
    Ok(())
}
