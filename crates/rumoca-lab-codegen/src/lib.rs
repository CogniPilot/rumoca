//! Host-side simulation code generation. No target-runtime dependencies.
mod astronomy;
mod audio;
mod authoring;
pub(crate) mod catalog;
mod deck;
mod display;
mod earth_view;
mod entity_views;
mod flight;
mod glb;
mod ground_lights;
mod gui;
mod harbor;
mod identification;
mod island;
mod materials;
pub mod meshes;
mod models;
mod ocean;
mod preview;
mod raster_ops;
mod recordings;
mod sky;
mod training;
mod viewport;
mod water_ops;

pub use models::rust_ode;

use anyhow::{Context, Result, ensure};
use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Host {
    View,
    PackAssets,
    Authoring,
    Training,
    TrainingCatalog,
    Bevy,
    WebGpu,
    Web,
    All,
}

struct Outputs {
    host: Host,
    root: PathBuf,
    destination: PathBuf,
    tracked: Option<BTreeSet<String>>,
}

impl Outputs {
    fn includes(&self, host: Host) -> bool {
        self.host == host
            || self.host == Host::All
            || (self.host == Host::Web && host == Host::WebGpu)
    }

    fn write(&self, relative: &str, source: impl AsRef<[u8]>) -> Result<()> {
        check_model_source(relative)?;
        if self.host == Host::WebGpu {
            ensure!(
                Path::new(relative).parent() == Some(Path::new(models::SHADERS_DIR))
                    && source_extension(relative) == "wgsl",
                "unexpected host asset in the standalone WebGPU renderer: {relative}"
            );
        }
        if let Some(index) = &self.tracked {
            ensure!(
                !index.contains(relative),
                "generated output {relative} is tracked. Remove it from the Git index and rebuild from Modelica"
            );
            return Ok(());
        }
        let path = if self.host == Host::Training {
            relative
                .strip_prefix("packages/lab/viewer/")
                .context("expected a viewer asset in the training projection")?
        } else {
            relative
        };
        let path = self.destination.join(path);
        let bytes = source.as_ref();
        if fs::read(&path).as_deref().ok() == Some(bytes) {
            return Ok(());
        }
        fs::create_dir_all(path.parent().context("Missing output directory")?)?;
        let tmp = path.with_extension(format!("tmp-{}", std::process::id()));
        fs::write(&tmp, bytes)?;
        fs::rename(&tmp, &path).with_context(|| path.display().to_string())
    }
}

fn current(path: &Path, dependencies: &[&Path]) -> bool {
    let Ok(output) = fs::metadata(path) else {
        return false;
    };
    let Ok(written) = output.modified() else {
        return false;
    };
    output.len() > 20
        && dependencies.iter().all(|dep| {
            fs::metadata(dep)
                .and_then(|m| m.modified())
                .is_ok_and(|t| t <= written)
        })
}

pub fn workspace() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("crates/rumoca-lab-codegen must have a project root")
        .to_owned()
}

// The Blender recipe reads the source swatches and bakes each map into
// Blender's temporary directory. Only the exported runtime meshes ship.
fn airframe_intermediate(path: &str) -> bool {
    let Some(file) = path.strip_prefix("modelica/packs/RumPakStd/Entities/F16/Resources/") else {
        return false;
    };
    if file == "Source/F16.blend" {
        return true;
    }
    if let Some(skin) = file.strip_prefix("Materials/painted-aluminum-") {
        return matches!(
            skin,
            "upper.jpg"
                | "lower.jpg"
                | "forward.jpg"
                | "radome.jpg"
                | "normal.png"
                | "roughness.png"
        );
    }
    let Some(cabin) = file.strip_prefix("Materials/cabin-") else {
        return false;
    };
    ["graphite", "enamel", "fleece", "webbing"]
        .iter()
        .any(|finish| {
            matches!(
                cabin.strip_prefix(finish),
                Some(".jpg" | "-normal.png" | "-roughness.png")
            )
        })
}

fn shader_extension(ext: &str) -> bool {
    matches!(
        ext,
        "wesl"
            | "wgsl"
            | "glsl"
            | "gsl"
            | "hlsl"
            | "vert"
            | "frag"
            | "spv"
            | "comp"
            | "geom"
            | "metal"
            | "slang"
            | "vs"
            | "fs"
            | "vsh"
            | "fsh"
            | "tesc"
            | "tese"
            | "spirv"
            | "shader"
    )
}

fn source_extension(path: &str) -> &str {
    Path::new(path)
        .extension()
        .and_then(|ext| ext.to_str())
        .unwrap_or_default()
}

// Run for both inputs and prospective outputs, including adapter templates.
fn check_model_source(path: &str) -> Result<()> {
    if !path.starts_with("modelica/") {
        return Ok(());
    }
    let name = path.to_ascii_lowercase();
    let source = name
        .strip_suffix(".jinja")
        .or_else(|| name.strip_suffix(".jinja2"))
        .or_else(|| name.strip_suffix(".j2"))
        .unwrap_or(&name);
    let ext = source_extension(source);
    ensure!(
        !shader_extension(ext)
            && !matches!(
                ext,
                "js" | "mjs" | "cjs" | "jsx" | "ts" | "mts" | "cts" | "tsx"
            ),
        "host code {path} in modelica/. Define behavior in Modelica and generate host bindings outside the library"
    );
    Ok(())
}

fn recorded_sound(path: &str) -> bool {
    let Some(path) = path
        .strip_prefix("modelica/packs/RumPakStd/")
        .and_then(|name| name.strip_suffix(".opus"))
    else {
        return false;
    };
    if let Some(clip) = path.strip_prefix("Entities/F16/Resources/Audio/") {
        return ["engine-", "alert-", "com2-"]
            .iter()
            .any(|prefix| clip.starts_with(prefix));
    }
    path.starts_with("Resources/Audio/Effects/alert-")
}

fn check_tracked_source(path: &str) -> Result<()> {
    check_model_source(path)?;
    if let Some(file) = path.strip_prefix("crates/rumoca-adapter-threejs/templates/") {
        ensure!(
            rumoca_adapter_threejs::is_template(file),
            "unexpected Three.js template {file}. Use the shared stage and a Modelica model"
        );
    }
    ensure!(
        !recorded_sound(path),
        "generated recording {path} is tracked"
    );
    let in_lab = path.starts_with("crates/rumoca-lab")
        || path.starts_with("packages/lab/")
        || path.starts_with("crates/rumoca-adapter-bevy/")
        || path.starts_with("crates/rumoca-adapter-threejs/");
    let ext = source_extension(path).to_ascii_lowercase();
    ensure!(
        !in_lab || !shader_extension(&ext),
        "shader {path} is tracked. Generate it with the presentation models"
    );
    if in_lab || path.starts_with("modelica/") {
        let normalized = path.to_ascii_lowercase();
        let compiled = matches!(ext.as_str(), "wasm" | "fmu" | "rumsim" | "o" | "rlib");
        let vendor = path == "packages/lab/viewer/vendor/apriltag-wasm.wasm";
        ensure!(
            !normalized.contains("/generated/")
                && !normalized.ends_with("/generated.rs")
                && (!compiled || vendor),
            "generated output {path} is tracked"
        );
    }
    Ok(())
}

fn reject_index_matches(root: &Path, pattern: &str, files: &[&str], reason: &str) -> Result<()> {
    let matches = Command::new("git")
        .current_dir(root)
        .args(["grep", "--cached", "-IlE", "-e", pattern, "--"])
        .args(files)
        .output()
        .context("inspect indexed simulator sources")?;
    match matches.status.code() {
        Some(1) => Ok(()),
        Some(0) => anyhow::bail!("{reason}\n{}", String::from_utf8_lossy(&matches.stdout)),
        _ => anyhow::bail!(
            "could not inspect indexed sources: {}",
            String::from_utf8_lossy(&matches.stderr)
        ),
    }
}

fn check_source_contents(root: &Path) -> Result<()> {
    reject_index_matches(
        root,
        concat!(
            r"(<script([[:space:]>])|(^|[^[:alnum:]_])",
            r"(THREE[.]|[Bb]evy::|gl_(FragColor|Position|FragCoord)|",
            r"@(vertex|fragment|compute)([[:space:](]|$)))"
        ),
        &[
            "modelica/*.mo",
            "modelica/*.mo.jinja",
            "modelica/*.html",
            "modelica/*.svg",
            "modelica/*.json",
        ],
        "Embedded renderer code in the Modelica library. Generate backend bindings in the Lab build.",
    )?;
    reject_index_matches(
        root,
        concat!(
            r"^[[:space:]]*(//|#|/\*|<!--)[[:space:]]*(@?[Gg]enerated (by|from|file)|",
            r"[Aa]uto-?generated|[Dd]o not edit|[Mm]achine.generated)"
        ),
        &[
            "packages/lab/*.js",
            "packages/lab/*.mjs",
            "packages/lab/*.rs",
            "crates/rumoca-lab*/*.rs",
            "crates/rumoca-adapter-bevy/*.rs",
            "crates/rumoca-adapter-threejs/*.rs",
            "modelica/packs/*.mo",
            "modelica/Rumoca/Rendering/*.mo",
            "modelica/Rumoca/GUI/*.mo",
            "modelica/Rumoca/Audio/*.mo",
            "modelica/Rumoca/Simulation/*.mo",
        ],
        "Generated Lab source in the index. Keep the model or template and generate the output during the build.",
    )
}

// Only the explicit repository check depends on Git. Ordinary builds must
// also work from a source archive, even with no .git directory.
fn tracked_files(root: &Path) -> Result<BTreeSet<String>> {
    let index = Command::new("git")
        .current_dir(root)
        .args(["ls-files", "--cached", "-z"])
        .output()
        .context("inspect tracked simulator outputs")?;
    ensure!(
        index.status.success(),
        "could not inspect the Git index: {}",
        String::from_utf8_lossy(&index.stderr)
    );
    let paths = String::from_utf8(index.stdout)?;
    let paths: BTreeSet<_> = paths.split_terminator('\0').map(str::to_owned).collect();
    for path in &paths {
        check_tracked_source(path)?;
        ensure!(
            !meshes::generated(path),
            "generated scene {path} is tracked"
        );
        ensure!(
            !airframe_intermediate(path),
            "generated airframe file {path} is tracked"
        );
    }
    check_source_contents(root)?;
    Ok(paths)
}

pub fn generate(
    host: Host,
    destination: PathBuf,
    check: bool,
    filter: Option<String>,
) -> Result<()> {
    let root = workspace();
    let tracked = check.then(|| tracked_files(&root)).transpose()?;
    let outputs = Outputs {
        host,
        root,
        destination,
        tracked,
    };
    // Deep expression trees must work on the smaller Windows build-script stack too.
    std::thread::Builder::new()
        .stack_size(32 * 1024 * 1024)
        .spawn(move || {
            if host == Host::TrainingCatalog {
                gui::browser_controls(&outputs)?;
                return training::render(&outputs);
            }
            if host == Host::Training {
                return models::training_only(&outputs);
            }
            if host == Host::WebGpu {
                return models::renderer_only(&outputs);
            }
            if host == Host::Authoring {
                return authoring::render(&outputs);
            }
            if filter.is_none() {
                if outputs.includes(Host::Web) {
                    authoring::render(&outputs)?;
                }
                astronomy::render(&outputs)?;
                if host != Host::Bevy {
                    audio::render(&outputs)?;
                }
            }
            if host == Host::PackAssets {
                ensure!(
                    cfg!(feature = "recordings"),
                    "Pack assets require the recordings feature"
                );
                {
                    let mut session = rumoca_compile::Session::default();
                    let source = outputs.root.join("modelica/Rumoca/Audio/package.mo");
                    session
                        .add_document(&source.to_string_lossy(), &fs::read_to_string(&source)?)?;
                    recordings::render(&mut session, &outputs)?;
                }
                return Ok(());
            }
            gui::render_panels(&outputs, filter.as_deref())?;
            if filter.is_none() {
                glb::render(&outputs)?;
                models::render(&outputs)?;
            }
            Ok(())
        })?
        .join()
        .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
}

pub fn build(host: Host) {
    let root = workspace();
    for name in [
        "modelica/Rumoca",
        "modelica/packs",
        "crates/rumoca-lab-codegen",
        "crates/rumoca-lab/src/audio/radio.rs",
        "crates/rumoca-lab/src/audio/receiver.rs",
        "packages/lab/authoring/speech/prepare.mjs",
        "packages/lab/authoring/speech/package-lock.json",
        "crates/rumoca-adapter-threejs",
        "examples/benchmarks/compute_identification/functions",
        "crates/rumoca-phase-codegen/src/templates/rust-ode/typed_owners.rs.jinja",
        "crates/rumoca-phase-codegen/src/templates/wgsl-ode/typed_functions.jinja",
    ] {
        println!("cargo:rerun-if-changed={}", root.join(name).display());
    }
    for entry in fs::read_dir(root.join("packages/lab")).expect("sim templates") {
        let path = entry.expect("template").path();
        if path.extension().is_some_and(|ext| ext == "jinja") {
            println!("cargo:rerun-if-changed={}", path.display());
        }
    }
    let directory = PathBuf::from(std::env::var_os("OUT_DIR").expect("Cargo build script"));
    generate(host, directory, false, None).expect("generate Modelica views");
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn standalone_renderer_excludes_host_assets() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let outputs = Outputs {
            host: Host::WebGpu,
            root: workspace(),
            destination: dir.path().to_owned(),
            tracked: None,
        };
        assert!(!outputs.includes(Host::Web));
        assert!(!outputs.includes(Host::Bevy));
        let folder = models::SHADERS_DIR;
        outputs.write(&format!("{folder}/earth.wgsl"), "")?;
        for path in ["viewer.mjs", "ShoreVertex.glsl", "earth.wesl"] {
            assert!(outputs.write(&format!("{folder}/{path}"), "").is_err());
        }
        Ok(())
    }

    #[test]
    fn repository_check_inspects_staged_contents() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let root = dir.path();
        let git = |args: &[&str]| -> Result<()> {
            let status = Command::new("git")
                .current_dir(root)
                .args(args)
                .env_remove("GIT_DIR")
                .env_remove("GIT_WORK_TREE")
                .env_remove("GIT_INDEX_FILE")
                .status()?;
            ensure!(status.success(), "git {args:?} failed");
            Ok(())
        };
        git(&["init", "--quiet"])?;
        for (path, bad) in [
            ("modelica/Pack/Camera.mo", "THREE.PerspectiveCamera"),
            ("modelica/Pack/Material.mo", "@fragment fn main()"),
            ("modelica/Pack/Scene.mo", "bevy::prelude"),
            ("packages/lab/viewer/copied.mjs", "// Generated by a build"),
            (
                "modelica/Rumoca/Simulation/Motion.mo",
                "  // Generated from a fit",
            ),
        ] {
            let file = root.join(path);
            fs::create_dir_all(file.parent().unwrap())?;
            fs::write(&file, bad)?;
            git(&["add", "--force", path])?;
            fs::write(&file, "// Three.js is a renderer choice")?;
            let err = check_source_contents(root).unwrap_err().to_string();
            assert!(err.contains(path), "{err}");
            git(&["add", "--force", path])?;
            check_source_contents(root)?;
        }
        Ok(())
    }

    #[test]
    fn simulator_shaders_and_stale_outputs_are_build_products() {
        for path in [
            "packages/lab/viewer/veh.GLSL",
            "crates/rumoca-lab-bevy/src/planet.wesl",
            "crates/rumoca-adapter-bevy/src/pipeline.wgsl",
            "crates/rumoca-adapter-threejs/templates/pipeline.glsl",
            "crates/rumoca-adapter-threejs/templates/airfield.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/fair-weather.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/subsea.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/city-stock.mjs.jinja",
            "crates/rumoca-adapter-threejs/templates/training.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/PlanetView.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/CloudView.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/flow.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/basin.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/survey-instrument.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/surface-grid.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/surface.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/harbor.jinja",
            "crates/rumoca-adapter-threejs/templates/island.mjs.jinja",
            "crates/rumoca-adapter-threejs/templates/moving-stock.mjs.jinja",
            "crates/rumoca-adapter-threejs/templates/stock-finish.mjs.jinja",
            "crates/rumoca-adapter-threejs/templates/marine-finish.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/submerged-lamp.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/coast-cycle.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/coast-crest.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/coast-wash.glsl.jinja",
            "crates/rumoca-adapter-threejs/templates/ocean-grid.jinja",
            "crates/rumoca-adapter-threejs/templates/ocean-finish.jinja",
            "crates/rumoca-adapter-threejs/templates/effect.mjs.jinja",
            "packages/lab/viewer/generated/stale.mjs",
            "packages/lab/generated/old.bin",
            "modelica/packs/Flight/generated/helper.mo",
            "packages/lab/viewer/sim.wasm",
            "crates/rumoca-lab/src/audio/generated.rs",
            "modelica/packs/Flight/Resources/Vehicle.fmu",
            "packages/lab/stale.rumsim",
            "modelica/packs/RumPakStd/Entities/F16/Resources/Audio/com2-af-bella.opus",
            "modelica/packs/RumPakStd/Entities/F16/Resources/Audio/engine-start.opus",
            "modelica/packs/RumPakStd/Resources/Audio/Effects/alert-terrain.opus",
        ] {
            assert!(check_tracked_source(path).is_err(), "{path}");
        }
        check_tracked_source(
            "modelica/packs/RumPakStd/Entities/Defender110/Resources/Audio/engine-start.opus",
        )
        .unwrap();
        check_tracked_source("packages/lab/viewer/vendor/apriltag-wasm.wasm").unwrap();
        check_tracked_source("crates/rumoca-adapter-threejs/templates/stage.jinja").unwrap();
        check_tracked_source("crates/rumoca-lab-codegen/targets/material/view.wgsl.jinja").unwrap();
    }

    #[test]
    fn modelica_packages_reject_scripts_and_shaders() {
        for file in [
            "a.js",
            "b.mjs",
            "c.CJS",
            "d.tsx",
            "e.mjs.jinja",
            "f.d.ts",
            "g.wgsl",
            "m.wesl",
            "h.GLSL",
            "i.wgsl.jinja",
            "j.vert",
            "k.frag",
            "l.hlsl",
            "m.comp",
            "n.metal",
            "o.slang",
            "p.gsl",
            "q.glsl.j2",
            "r.wgsl.jinja2",
            "s.vsh",
            "t.fsh",
            "u.shader",
            "v.spirv",
        ] {
            assert!(check_model_source(&format!("modelica/Rumoca/Resources/{file}")).is_err());
        }
        for file in [
            "modelica/A.mo",
            "modelica/packs/a.json",
            "packages/lab/viewer/generated/a.mjs",
        ] {
            check_model_source(file).unwrap();
        }
    }
}
