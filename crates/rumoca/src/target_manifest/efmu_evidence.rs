// SPDX-License-Identifier: Apache-2.0
//! Evidence from the actual refinement and publication. No second projection.
use super::{CompilationResult, ManifestRenderer, TargetBundle, TargetManifest};
use crate::{compile_products, packaging};
use anyhow::{Context, Result, ensure};
use rumoca_ir_galec::package::AlgorithmCodePackage;
use rumoca_sim::algorithm_block::RefinedAlgorithmBlock;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::cell::RefCell;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

fn hash(bytes: impl AsRef<[u8]>) -> String {
    format!("{:x}", Sha256::digest(bytes))
}

pub(super) fn capture(
    manifest: &TargetManifest,
    package: &AlgorithmCodePackage,
    block: &RefinedAlgorithmBlock,
    reference: &RefinedAlgorithmBlock,
) -> Result<Option<Box<Value>>> {
    if manifest.deployment_class.as_deref() != Some("efmi") || manifest.package.is_none() {
        return Ok(None);
    }
    let mut schedule = json!({
        "policy":package.emission_policy(),
        "choices":package.product_choices(),
        "compact_workspace":block.workspace().compact(),
        "shared_calls":block.shared_calls(),
        "terminal_plan":block.terminal_plan(),
        "terminal_initialization_plan":block.terminal_initialization_plan(),
        "selection": if manifest.product_graph.is_some() {"product_graph"}
            else if manifest.embedded_schedule.is_some() {"embedded_schedule"} else {"policy"},
    });
    schedule.sort_all_objects();
    let digest = |program: &rumoca_ir_solve::SolveAlgorithmBlock| {
        program
            .digest()
            .map(|d| d.to_string())
            .map_err(|e| anyhow::anyhow!("{e}"))
    };
    let schedule_hash = hash(serde_json::to_vec(&schedule)?);
    Ok(Some(Box::new(json!({
        "format":"rumoca.efmu-evidence.v1",
        "credit":"none",
        "target":manifest.name,
        "compiler_version":env!("CARGO_PKG_VERSION"),
        "build_identity":rumoca_tool_build_info::build_identity(),
        "profile":block.arithmetic(),
        "solve_blake3":digest(block)?,
        "reference_solve_blake3":digest(reference)?,
        "logical_solve_blake3":digest(block.logical_program())?,
        "schedule":schedule,
        "schedule_sha256":schedule_hash,
        "deployed_resource_certificate":block.deployed_resource_certificate(),
        "input_bound_k":null,
        "finite_step_certificate":null,
        "resource_scope":"When present, Solve instruction and cell bounds only. Bulk operations count once. No byte, timing or stack claim.",
        "source_scope":"Nonempty in-memory DAE source buffers by SourceId. Missing buffers are unknown.",
        "misra":{"edition":"C:2025","assessment":"unverified"},
        "efmi":{"edition":"1.0.0 Beta 2","conformance":"unverified","open":"Released AlgorithmCode XSD conflicts with section 3.4."},
        "open":["input-domain","numeric-equivalence","fault-rollback","target-measurements","coverage","independent-review","tool-qualification-decision"],
    }))))
}

pub(super) struct Pending {
    path: PathBuf,
    record: Value,
    inputs: RefCell<BTreeMap<String, String>>,
}

impl Pending {
    pub(super) fn new(
        renderer: &ManifestRenderer,
        bundle: &TargetBundle,
        result: &CompilationResult,
        spec: &packaging::PackageSpec,
        output: &Path,
        root: &Path,
    ) -> Result<Option<Self>> {
        let ManifestRenderer::AlgorithmCode { renderer, .. } = renderer else {
            return Ok(None);
        };
        let (Some(record), Some(zip)) = (&renderer.evidence, &spec.zip) else {
            return Ok(None);
        };
        if zip.archive_path.extension().and_then(|x| x.to_str()) != Some("efmu") {
            return Ok(None);
        }
        let path = destination(&zip.archive_path, output, root)?;
        let mut record = (**record).clone();
        let map = result.dae.source_map();
        let sources: BTreeMap<_, _> = map
            .source_ids()
            .into_values()
            .filter_map(|id| {
                let (_, source) = map.get_source(id)?;
                (!source.is_empty()).then(|| (id.0.to_string(), hash(source)))
            })
            .collect();
        record["source_sha256"] = serde_json::to_value(sources)?;
        let manifest = match bundle {
            TargetBundle::Builtin { target } => target.manifest,
            TargetBundle::Directory { manifest, .. } => manifest.as_str(),
        };
        let mut inputs = BTreeMap::from([("target.toml".to_owned(), hash(manifest))]);
        for template in rumoca_phase_codegen::templates::shared_templates() {
            inputs.insert(format!("shared/{}", template.name), hash(template.source));
        }
        Ok(Some(Self {
            path,
            record,
            inputs: RefCell::new(inputs),
        }))
    }

    pub(super) fn observe(&self, key: &str, source: &str) -> Result<()> {
        let digest = hash(source);
        let previous = self
            .inputs
            .borrow_mut()
            .insert(format!("render/{key}"), digest.clone());
        ensure!(
            previous.is_none_or(|old| old == digest),
            "Render input changed during packaging"
        );
        Ok(())
    }

    pub(super) fn companion(&self) -> packaging::Companion<'_> {
        packaging::Companion {
            destination: &self.path,
            encode: Box::new(|files, archive| {
                let mut record = self.record.clone();
                let mut sha = Sha256::new();
                std::io::copy(archive, &mut sha)?;
                record["archive_sha256"] = format!("{:x}", sha.finalize()).into();
                let mut hashes = BTreeMap::new();
                for (path, bytes) in files {
                    let name = path
                        .to_str()
                        .context("Non-UTF8 package path")?
                        .replace(std::path::MAIN_SEPARATOR, "/");
                    hashes.insert(name, hash(bytes));
                }
                record["artifacts_sha256"] = serde_json::to_value(hashes)?;
                record["inputs_sha256"] = serde_json::to_value(self.inputs.borrow().clone())?;
                Ok(serde_json::to_vec_pretty(&record)?)
            }),
        }
    }
}

fn destination(archive: &Path, output: &Path, root: &Path) -> Result<PathBuf> {
    let path = archive.with_extension("efmu.evidence.json");
    compile_products::require_target_destination_absent(output, &path)?;
    let path = compile_products::absolute(&path)?;
    let root = compile_products::absolute(root)?;
    ensure!(
        !path.starts_with(&root) && !root.starts_with(&path),
        "Evidence overlaps package root"
    );
    Ok(path)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn companion_never_overlaps_the_package_or_replaces_a_foreign_file() {
        let temp = tempfile::tempdir().unwrap();
        let out = temp.path();
        let archive = out.join("Example.efmu");
        let root = out.join("Example");
        let file = destination(&archive, out, &root).unwrap();
        assert_eq!(file.file_name().unwrap(), "Example.efmu.evidence.json");
        assert!(destination(&archive, out, &file).is_err());
        assert!(destination(&archive, out, &file.join("nested")).is_err());
        std::fs::write(&file, b"foreign").unwrap();
        assert!(destination(&archive, out, &root).is_err());
        assert_eq!(std::fs::read(file).unwrap(), b"foreign");
    }
}
