//! Export pack meshes only for applications that actually publish or draw them.
#[cfg(feature = "charts")]
mod charts;

use crate::{current, workspace};
use anyhow::{Context, Result, ensure};
use std::{
    env,
    fmt::Write,
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const PACK: &str = "modelica/packs/RumPakStd";
const SUNDANCER: &str = "packages/lab/authoring/Entities/SeaRaySundancer320/export_sundancer.py";
const HOBIE: &str = "packages/lab/authoring/Entities/Hobie16/export.py";
const AGIBOT: &str = "packages/lab/authoring/Entities/AgibotA3Ultra/export.py";
const AIRPORT: &str = "modelica/packs/RumPakStd/Worlds/PurdueAirport/Resources/build-airport.py";
const EXPORTER: &str = "packages/lab/authoring/export-scenes.py";
const F16: &str = "packages/lab/authoring/Entities/F16";
const F16_INPUTS: &[&str] = &[
    "Entities/F16/Rig.mo",
    "Entities/F16/Resources/Materials/painted-aluminum-v4-source.png",
    "Entities/F16/Resources/Materials/cockpit-atlas.png",
];

struct Scene {
    input: &'static str,
    outputs: &'static [&'static str],
    roots: &'static str,
}

const SCENES: &[Scene] = &[
    Scene {
        input: AGIBOT,
        outputs: &["Entities/AgibotA3Ultra/Resources/Visualization/A3Walking.glb"],
        roots: "",
    },
    Scene {
        input: "modelica/packs/RumPakStd/Entities/Hobie16/Resources/Source/Hobie16.blend",
        outputs: &["Entities/Hobie16/Resources/Visualization/hobie-rigged.glb"],
        roots: "Hobie 16,CrewCentre",
    },
    Scene {
        input: "modelica/packs/RumPakStd/Entities/PilothouseSloop/Resources/Source/PilothouseSloop.blend",
        outputs: &["Entities/PilothouseSloop/Resources/Visualization/PilothouseSloop.glb"],
        roots: concat!(
            "Hull section 0,Hull section 1,Hull section 2,Hull section 3,Hull section 4,",
            "Hull section 5,Hull section 6,Hull section 7,Hull section 8,Hull section 9,",
            "Hull section 10,Hull section 11,Hull section 12,Hull section 13,Hull section 14,",
            "Hull section 17,Hull section 18,Hull section 19,Hull section 20,Hull section 21,",
            "WindMain,WindJib,Rudder"
        ),
    },
    Scene {
        input: "modelica/packs/RumPakStd/Entities/Rdd2/Resources/Source/RDD2.blend",
        outputs: &["Entities/Rdd2/Resources/Visualization/rdd2.glb"],
        roots: "RDD2_Airframe,RDD2_Prop_0,RDD2_Prop_1,RDD2_Prop_2,RDD2_Prop_3",
    },
    Scene {
        input: "modelica/packs/RumPakStd/Entities/SeaRaySundancer320/Resources/Source/Sundancer320.blend",
        outputs: &["Entities/SeaRaySundancer320/Resources/Visualization/sundancer-320.glb"],
        roots: concat!(
            "Steering_wheel_pivot,Throttle_port_pivot,Throttle_starboard_pivot,WindowFrames,",
            "HullWindows,Furnishings,Coachroof,SearchlightPivot,Console,Panel4,Panel5,Panel6,",
            "Hull,Panel1,Panel2,Panel3,Deck,Stern,Glazing,PortWiper,StarboardWiper,Walkthrough,",
            "Companionway,Interior,TV,Screen"
        ),
    },
    Scene {
        input: AIRPORT,
        outputs: &["Worlds/PurdueAirport/Resources/Visualization/PurdueAirport.glb"],
        roots: "",
    },
    Scene {
        input: "modelica/packs/RumPakStd/Entities/Cubs2/Resources/Source/Cubs2.blend",
        outputs: &["Entities/Cubs2/Resources/Visualization/Cubs2.glb"],
        roots: "Airframe,LeftAileron,RightAileron,Elevator,Rudder,Propeller,LeftWheel,RightWheel,Tailwheel",
    },
    Scene {
        input: "modelica/packs/RumPakStd/Entities/Resources/Source/Buoy/Buoy.blend",
        outputs: &["Entities/Resources/Visualization/Buoy/Buoy.glb"],
        roots: "Buoy",
    },
    Scene {
        input: "packages/lab/authoring/Entities/F16/build-exterior.py",
        outputs: &[
            "Entities/F16/Resources/Visualization/F16.glb",
            "Entities/F16/Resources/Visualization/F16-game.glb",
        ],
        roots: "", // The recipe verifies each output against its own rig.
    },
];

fn outputs() -> impl Iterator<Item = &'static str> {
    SCENES
        .iter()
        .flat_map(|scene| scene.outputs)
        .chain(crate::catalog::OUTPUTS)
        .copied()
}

fn generated_chart(path: &str) -> bool {
    if !matches!(path.rsplit('/').next(), Some("chart.png" | "chart.jpg")) {
        return false;
    }
    let parts: Vec<_> = path.split('/').collect();
    matches!(
        parts.as_slice(),
        [
            "modelica",
            "packs",
            _,
            "Worlds",
            _,
            "Resources",
            "Visualization",
            _
        ]
    )
}

pub(super) fn generated(path: &str) -> bool {
    generated_chart(path)
        || path
            .strip_prefix(PACK)
            .and_then(|path| path.strip_prefix('/'))
            .is_some_and(|path| outputs().any(|output| output == path))
}

fn recipe(root: &Path, scene: &Scene) -> Option<PathBuf> {
    match scene.input.rsplit('/').next()? {
        "Hobie16.blend" => Some(root.join(HOBIE)),
        "Sundancer320.blend" => Some(root.join(SUNDANCER)),
        _ => None,
    }
}

fn dependencies(root: &Path, scene: &Scene) -> Result<Vec<PathBuf>> {
    let mut files = vec![root.join(EXPORTER)];
    if scene.input.ends_with(".blend") {
        files.push(root.join(scene.input));
        files.extend(recipe(root, scene));
        return Ok(files);
    }
    if scene.input == AGIBOT {
        let entity = root.join(PACK).join("Entities/AgibotA3Ultra");
        files.push(root.join(AGIBOT));
        files.push(entity.join("model.json"));
        files.push(entity.join("Resources/Visualization/A3Training.glb"));
        return Ok(files);
    }
    if scene.input == AIRPORT {
        files.push(root.join(AIRPORT));
        let airport = root.join(PACK).join("Worlds/PurdueAirport");
        files.extend(["Layout.mo", "Terrain.mo", "TerrainData.mo"].map(|file| airport.join(file)));
        for entry in fs::read_dir(airport.join("Resources/Source"))? {
            let path = entry?.path();
            if path.is_file() {
                files.push(path);
            }
        }
        files.sort();
        return Ok(files);
    }
    let source = root.join(F16);
    for entry in fs::read_dir(&source)? {
        let path = entry?.path();
        if path.extension().is_some_and(|ext| ext == "py") {
            files.push(path);
        }
    }
    files.push(source.join("Materials/derive-maps.py"));
    files.extend(F16_INPUTS.iter().map(|file| root.join(PACK).join(file)));
    files.sort();
    Ok(files)
}

fn blender() -> PathBuf {
    if let Some(paths) = env::var_os("PATH") {
        let name = format!("blender{}", env::consts::EXE_SUFFIX);
        if let Some(binary) = env::split_paths(&paths)
            .map(|dir| dir.join(&name))
            .find(|path| path.is_file())
        {
            return binary;
        }
    }
    if cfg!(target_os = "macos") {
        let app = Path::new("/Applications/Blender.app/Contents/MacOS/Blender");
        if app.is_file() {
            return app.to_owned();
        }
    }
    if cfg!(windows)
        && let Some(folder) = env::var_os("ProgramFiles")
    {
        let install = PathBuf::from(folder).join("Blender Foundation");
        if let Some(path) = fs::read_dir(install)
            .into_iter()
            .flatten()
            .filter_map(Result::ok)
            .map(|entry| entry.path().join("blender.exe"))
            .filter(|candidate| candidate.is_file())
            .max()
        {
            return path;
        }
    }
    "blender".into()
}

fn export_catalog(root: &Path, destination: &Path) -> Result<()> {
    let src = root.join("crates/rumoca-lab-codegen/src");
    let files = [
        "catalog.rs",
        "catalog/mesh.rs",
        "catalog/devices.rs",
        "catalog/mic.rs",
    ]
    .map(|p| src.join(p));
    let inputs = files.each_ref().map(PathBuf::as_path);
    if crate::catalog::OUTPUTS
        .iter()
        .all(|path| current(&destination.join(path), &inputs))
    {
        return Ok(());
    }
    fs::create_dir_all(destination)?;
    let stage = tempfile::tempdir_in(destination)?;
    crate::catalog::save(stage.path())?;
    for path in crate::catalog::OUTPUTS {
        let output = destination.join(path);
        if current(&output, &inputs) {
            continue;
        }
        fs::create_dir_all(output.parent().context("missing mesh directory")?)?;
        fs::rename(stage.path().join(path), output)?;
    }
    Ok(())
}

fn export_scenes(root: &Path, destination: &Path, scenes: &[Scene]) -> Result<()> {
    let mut command = Command::new(blender());
    command
        .args([
            "--factory-startup",
            "--disable-autoexec",
            "--background",
            "--threads",
            "2",
            "--python-exit-code",
            "1",
            "--python",
        ])
        .arg(root.join(EXPORTER))
        .arg("--");
    let mut pending = false;
    for scene in scenes {
        let files = dependencies(root, scene)?;
        let inputs: Vec<_> = files.iter().map(PathBuf::as_path).collect();
        if scene
            .outputs
            .iter()
            .any(|path| !current(&destination.join(path), &inputs))
        {
            command
                .arg(root.join(scene.input))
                .arg(destination.join(scene.outputs[0]))
                .arg(scene.roots)
                .arg(recipe(root, scene).unwrap_or_default());
            pending = true;
        }
    }
    if !pending {
        return Ok(());
    }
    let result = command.output().context(
        "The Standard Pack's editable scenes need Blender 5.1. Install Blender or put its executable on PATH"
    )?;
    ensure!(
        result.status.success(),
        "Blender scene export failed: {}\n{}",
        String::from_utf8_lossy(&result.stdout),
        String::from_utf8_lossy(&result.stderr)
    );
    for output in scenes.iter().flat_map(|scene| scene.outputs) {
        let path = destination.join(output);
        ensure!(path.is_file(), "Blender did not export {}", path.display());
    }
    Ok(())
}

/// A survey can need a single generated world before the rest of the pack is built.
pub(super) fn scene_bytes(outputs: &crate::Outputs, path: &Path) -> Result<Vec<u8>> {
    let scene = SCENES.iter().find(|scene| {
        scene
            .outputs
            .iter()
            .any(|name| Path::new(PACK).join(name) == path)
    });
    let Some(scene) = scene else {
        let source = outputs.root.join(path);
        return fs::read(&source).with_context(|| source.display().to_string());
    };
    let requested = outputs.destination.join(path);
    let inputs = dependencies(&outputs.root, scene)?;
    if current(
        &requested,
        &inputs.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    ) {
        return Ok(fs::read(requested)?);
    }
    // A check may use an existing export, but must never populate the checkout.
    let scratch = outputs
        .tracked
        .is_some()
        .then(tempfile::tempdir)
        .transpose()?;
    let destination = scratch
        .as_ref()
        .map_or(outputs.destination.as_path(), |dir| dir.path());
    let destination = std::path::absolute(destination)?;
    export_scenes(
        &outputs.root,
        &destination.join(PACK),
        std::slice::from_ref(scene),
    )?;
    Ok(fs::read(destination.join(path))?)
}

pub fn export(destination: &Path) -> Result<Vec<String>> {
    let root = workspace();
    let destination = std::path::absolute(destination)?;
    export_catalog(&root, &destination.join(PACK))?;
    export_scenes(&root, &destination.join(PACK), SCENES)?;
    let paths = outputs().map(|output| format!("{PACK}/{output}"));
    #[cfg(feature = "charts")]
    let paths = paths.chain(charts::export(&root, &destination)?);
    Ok(paths.collect())
}

pub fn build_desktop() {
    println!("cargo:rerun-if-env-changed=PATH");
    let root = workspace();
    for scene in SCENES {
        for file in dependencies(&root, scene).expect("resolve scene inputs") {
            println!("cargo:rerun-if-changed={}", file.display());
        }
    }
    let dir = PathBuf::from(env::var_os("OUT_DIR").expect("Cargo build script"));
    let paths = export(&dir).expect("build desktop scenes and charts");
    let mut registry = String::from("&[\n");
    for relative in paths {
        writeln!(
            registry,
            r#"("{relative}", include_bytes!(concat!(env!("OUT_DIR"), "/{relative}"))),"#
        )
        .expect("write the embedded scene list");
    }
    registry.push_str("]\n");
    fs::write(dir.join("pack-scenes.rs"), registry).expect("register the desktop scenes");
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn survey_reuses_private_export_without_populating_the_source_tree() -> Result<()> {
        let scratch = tempfile::tempdir()?;
        let outputs = crate::Outputs {
            host: crate::Host::All,
            root: scratch.path().join("library"),
            destination: scratch.path().join("staged"),
            tracked: Some(Default::default()),
        };
        let scene = SCENES.iter().find(|entry| entry.input == AIRPORT).unwrap();
        let path = Path::new(PACK).join(scene.outputs[0]);
        let inputs = outputs.root.join(AIRPORT);
        fs::create_dir_all(inputs.parent().unwrap().join("Source"))?;
        for file in dependencies(&outputs.root, scene)? {
            fs::create_dir_all(file.parent().unwrap())?;
            fs::write(file, b"input")?;
        }
        let export = outputs.destination.join(&path);
        fs::create_dir_all(export.parent().unwrap())?;
        let bytes = b"current private scene for the lamp survey";
        fs::write(export, bytes)?;
        assert_eq!(scene_bytes(&outputs, &path)?, bytes);
        assert!(!outputs.root.join(path).exists());
        Ok(())
    }
}
