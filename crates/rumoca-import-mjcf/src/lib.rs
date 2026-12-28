// SPDX-License-Identifier: Apache-2.0
//! Import the floating, hinge-only subset consumed by MultiBodyLie.
use anyhow::{Context, Result, ensure};
use clap::Parser;
use glam::{DMat3, DQuat, DVec3};
use roxmltree::{Document, Node};
use rumoca_import_robot::{
    assets::Roots,
    package::{self, Options, Package},
};
use serde::Deserialize;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::path::Path;
use std::{collections::BTreeMap, fs, io::Read, path::PathBuf};

mod coordinates;
pub mod mjb;
mod preview;
mod scene;
mod shells;
#[cfg(test)]
mod tests;
pub mod xml;

/// Import a floating-base MJCF robot with explicit hinge joints into Modelica.
#[derive(Parser)]
struct Args {
    mjcf: PathBuf,
    /// New entity directory, or a .mo path for the legacy profile exporter.
    output: PathBuf,
    #[command(flatten)]
    options: Options,
    /// Optional second MJCF with matching body names and visual assets.
    #[arg(long)]
    visual_source: Option<PathBuf>,
    /// Export only the constrained training tables from a compatible MJB.
    #[arg(long)]
    training_data: bool,
    /// JSON describing the receiving package, contact filters and sensor mounts.
    #[arg(long)]
    profile: Option<PathBuf>,
    /// Write a renderer-independent mesh, sensor and link manifest.
    #[arg(long)]
    visual_manifest: Option<PathBuf>,
    /// Bake local binary STL visuals to a Y-up GLB in the initial pose.
    #[arg(long, requires = "mesh_dir")]
    preview: Option<PathBuf>,
    /// Read only mesh files under this directory. No automatic meshdir lookup.
    #[arg(long, requires = "preview")]
    mesh_dir: Option<PathBuf>,
}

#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct Profile {
    source: Option<String>,
    license: Option<String>,
    models: Vec<String>,
    contact_prefixes: Vec<String>,
    contact_suffix: String,
    link_shells: Option<shells::Selection>,
    lidar: Option<String>,
    imu_sites: Vec<String>,
    optics: BTreeMap<String, [String; 2]>,
    interaction: Value,
    camera: Option<String>,
}

fn attr<'a>(node: Node<'a, '_>, key: &str) -> Result<&'a str> {
    node.attribute(key)
        .with_context(|| format!("missing {key} on {}", node.tag_name().name()))
}

fn numbers(raw: &str) -> Result<Vec<f64>> {
    raw.split_whitespace()
        .map(|s| {
            let x = s.parse::<f64>()?;
            ensure!(x.is_finite(), "non-finite MJCF value {s}");
            Ok(x)
        })
        .collect()
}

fn vector<const N: usize>(node: Node, key: &str, default: [f64; N]) -> Result<[f64; N]> {
    let Some(raw) = node.attribute(key) else {
        return Ok(default);
    };
    numbers(raw)?.try_into().map_err(|_| {
        anyhow::anyhow!(
            "expected {N} values for {key} on {:?}",
            node.attribute("name")
        )
    })
}

fn xyz(n: Node) -> Result<[f64; 3]> {
    vector(n, "pos", [0.; 3])
}

fn rotation(n: Node) -> Result<DQuat> {
    ensure!(
        ["euler", "axisangle", "xyaxes", "zaxis"]
            .iter()
            .all(|key| !n.has_attribute(*key)),
        "expected quaternion orientation"
    );
    rumoca_import_robot::orientation(vector(n, "quat", [1., 0., 0., 0.])?)
}

fn inertia(node: Node) -> Result<rumoca_import_robot::SpatialInertia> {
    rumoca_import_robot::principal_inertia(
        vector(node, "mass", [0.])?[0],
        xyz(node)?,
        rotation(node)?,
        vector(node, "diaginertia", [0.; 3])?,
    )
}

fn one<'a, 'b>(node: Node<'a, 'b>, tag: &str) -> Result<Node<'a, 'b>> {
    let mut children = node.children().filter(|n| n.has_tag_name(tag));
    let first = children
        .next()
        .with_context(|| format!("missing {tag} on {:?}", node.attribute("name")))?;
    ensure!(children.next().is_none(), "expected only one {tag}");
    Ok(first)
}

#[derive(Default)]
struct Tree<'a> {
    bodies: Vec<Node<'a, 'a>>,
    parents: Vec<usize>,
    joints: Vec<Node<'a, 'a>>,
    data: Value,
    links: Vec<Value>,
    tensors: Vec<[[f64; 6]; 6]>,
}

impl<'a> Tree<'a> {
    fn visit(&mut self, body: Node<'a, 'a>, parent: usize) -> Result<()> {
        let name = attr(body, "name")?;
        let mut attached = body
            .children()
            .filter(|n| n.has_tag_name("joint") || n.has_tag_name("freejoint"));
        let joint = attached.next().context("missing joint")?;
        ensure!(attached.next().is_none(), "multiple joints on {name}");
        let kind = if joint.has_tag_name("freejoint") {
            "free"
        } else {
            joint.attribute("type").unwrap_or("hinge")
        };
        ensure!(
            kind == if parent == 0 { "free" } else { "hinge" },
            "unsupported {kind} joint on {name}"
        );
        let node = one(body, "inertial")?;
        self.tensors.push(inertia(node).context(name.to_owned())?);
        let mut link = json!({"parent":parent,"center":xyz(node)?,"joint":null});
        if parent != 0 {
            ensure!(
                xyz(joint)? == [0.; 3] && vector(joint, "ref", [0.])? == [0.],
                "expected hinge at origin with zero reference"
            );
            let axis = DVec3::from(vector(joint, "axis", [0., 0., 1.])?)
                .try_normalize()
                .context("invalid hinge axis")?
                .to_array();
            link["joint"] = json!({"name":attr(joint,"name")?,"axis":axis});
            self.joints.push(joint);
        }
        self.bodies.push(body);
        self.links.push(link);
        self.parents.push(parent);
        let index = self.bodies.len();
        for child in body.children().filter(|n| n.has_tag_name("body")) {
            self.visit(child, index)?;
        }
        Ok(())
    }

    fn read(root: Node<'a, 'a>) -> Result<Self> {
        ensure!(
            root.has_tag_name("mujoco")
                && one(root, "compiler")?.attribute("angle") == Some("radian"),
            "expected radian MJCF"
        );
        ensure!(
            !root
                .children()
                .filter(|n| n.has_tag_name("default"))
                .any(|n| n.descendants().any(|c| c.has_tag_name("joint"))),
            "expand joint defaults first"
        );
        let body = one(one(root, "worldbody")?, "body")?;
        let mut tree = Self::default();
        tree.visit(body, 0)?;
        ensure!(!tree.joints.is_empty(), "at least one hinge required");
        let mut names = std::collections::BTreeSet::new();
        for link in &tree.bodies {
            ensure!(names.insert(attr(*link, "name")?), "duplicate body name");
        }
        names.clear();
        for joint in &tree.joints {
            ensure!(names.insert(attr(*joint, "name")?), "duplicate hinge name");
        }
        let initial = tree.initial(root)?;
        tree.data = coordinates::bindings(root, &tree.parents, &tree.joints, &initial)?;
        tree.parameters()?;
        Ok(tree)
    }

    fn initial(&self, root: Node) -> Result<Vec<f64>> {
        if let Some(key) = root
            .children()
            .filter(|n| n.has_tag_name("keyframe"))
            .flat_map(|n| n.children())
            .find(|n| n.has_tag_name("key"))
        {
            let qpos = numbers(attr(key, "qpos")?)?;
            ensure!(qpos.len() == 7 + self.joints.len(), "wrong keyframe size");
            ensure!(
                (qpos[3..7].iter().map(|v| v * v).sum::<f64>() - 1.).abs() < 1e-6,
                "invalid free quaternion"
            );
            return Ok(qpos);
        }
        let mut pose = xyz(self.bodies[0])?.to_vec();
        pose.extend(scene::quaternion(self.bodies[0])?);
        pose.resize(7 + self.joints.len(), 0.);
        Ok(pose)
    }

    fn parameters(&mut self) -> Result<()> {
        let hinges = &self.bodies[1..];
        self.data["bodies"] = json!(self.bodies.len());
        self.data["parent"] = json!(self.parents);
        self.data["inertia"] = json!(self.tensors);
        self.data["axis"] = Value::Array(
            self.links[1..]
                .iter()
                .map(|l| l["joint"]["axis"].clone())
                .collect(),
        );
        self.data["offset"] = json!(
            hinges
                .iter()
                .copied()
                .map(xyz)
                .collect::<Result<Vec<_>>>()?
        );
        let rotations = hinges
            .iter()
            .map(|b| {
                Ok(DMat3::from_quat(rotation(*b)?)
                    .transpose()
                    .to_cols_array_2d())
            })
            .collect::<Result<Vec<_>>>()?;
        self.data["mount"] = json!(rotations);
        for key in ["armature", "damping"] {
            let mut values = Vec::new();
            for joint in &self.joints {
                let [value] = vector(*joint, key, [0.])?;
                ensure!(value >= 0., "negative {key}");
                values.push(value);
            }
            self.data[key] = json!(values);
        }
        Ok(())
    }
}

fn modelica(name: &str, profile: &Profile, data: &Value, digest: &str) -> Result<String> {
    ensure!(
        rumoca_core::is_plain_identifier(name),
        "invalid Modelica package name"
    );
    ensure!(
        profile.source.is_some() || profile.models.is_empty(),
        "model bindings require a source package"
    );
    let base = profile.source.as_deref().unwrap_or("Rumoca.MultiBodyLie");
    ensure!(
        rumoca_core::is_plain_class_path(base),
        "invalid source package"
    );
    let geometry = if profile.source.is_some() {
        "Geometry"
    } else {
        "FloatingTree"
    };
    let mut bindings = Vec::new();
    for (key, value) in data.as_object().context("missing bindings")? {
        let literal = value.to_string().replace('[', "{").replace(']', "}");
        ensure!(
            !literal.contains("null"),
            "invalid numeric result for {key}"
        );
        bindings.push(format!("{key}={literal}"));
    }
    let license = profile.license.as_deref().unwrap_or("see source MJCF");
    ensure!(!license.contains(['\n', '\r']), "invalid license");
    let mut text = format!(
        "// Source MJCF SHA-256 {digest}\n// License {license}\nwithin;\npackage {name}\n  record Data\n    extends {base}.{geometry}(\n      {});\n  end Data;\n",
        bindings.join(",\n      ")
    );
    for model in &profile.models {
        ensure!(
            rumoca_core::is_plain_identifier(model),
            "invalid model name"
        );
        text.push_str(&format!(
            "  model {model}\n    extends {base}.{model}(rig=Data());\n  end {model};\n"
        ));
    }
    Ok(text + &format!("end {name};\n"))
}

fn file_identity(path: &std::path::Path) -> Result<PathBuf> {
    if path.try_exists()? {
        return Ok(path.canonicalize()?);
    }
    let parent = path
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or_else(|| std::path::Path::new("."));
    Ok(parent
        .canonicalize()?
        .join(path.file_name().context("expected a file name")?))
}

/// Import an entity, keeping the physical and visual inputs independent.
pub fn import(path: &Path, name: &str, options: &Options) -> Result<Package> {
    import_with_visuals(path, name, options, None)
}

pub fn import_with_visuals(
    path: &Path,
    name: &str,
    options: &Options,
    visual: Option<&Path>,
) -> Result<Package> {
    let roots = Roots::new(path, &options.asset_root)?;
    let mut robot = if binary(path)? {
        mjb::Model::read(&fs::read(path)?)?.assembly()?
    } else {
        xml::read(path, &roots)?
    };
    let roots = if let Some(source) = visual {
        let mut other = Roots::new(source, &options.asset_root)?;
        let mut model = xml::read(source, &other)?;
        xml::bind_meshes(&mut robot, &roots, false)?;
        xml::bind_meshes(&mut model, &other, true)?;
        other.add(
            path.canonicalize()?
                .parent()
                .context("missing physics directory")?,
        )?;
        robot.attach_visuals(model);
        other
    } else {
        roots
    };
    package::build(robot, roots, name, options)
}

fn binary(path: &Path) -> Result<bool> {
    let mut header = [0; 4];
    let n = fs::File::open(path)?.read(&mut header)?;
    Ok(path
        .extension()
        .is_some_and(|s| s.eq_ignore_ascii_case("mjb"))
        || n == 4 && i32::from_le_bytes(header) == 54321)
}

fn tables(args: &Args) -> Result<()> {
    let stem = args
        .output
        .file_stem()
        .and_then(|s| s.to_str())
        .context("invalid output name")?;
    let package = if args.options.within.is_empty() {
        stem.into()
    } else {
        format!("{}.{stem}", args.options.within)
    };
    let text = mjb::Model::read(&fs::read(&args.mjcf)?)?.training_data(&package)?;
    std::io::Write::write_all(&mut fs::File::create_new(&args.output)?, text.as_bytes())?;
    Ok(())
}

pub fn run() -> Result<()> {
    let args = Args::parse();
    if args.training_data {
        return tables(&args);
    }
    if !args.output.extension().is_some_and(|s| s == "mo") {
        ensure!(
            args.profile.is_none() && args.preview.is_none() && args.visual_manifest.is_none(),
            "use a .mo output for the legacy profile exporter"
        );
        let name = package::package_name(&args.output)?;
        return import_with_visuals(
            &args.mjcf,
            name,
            &args.options,
            args.visual_source.as_deref(),
        )?
        .publish(&args.output);
    }
    ensure!(
        args.visual_source.is_none()
            && args.options.within.is_empty()
            && !args.options.strict
            && args.options.asset_root.is_empty(),
        "use a package directory for entity import options"
    );
    ensure!(
        args.output.extension().is_some_and(|e| e == "mo"),
        "expected an output .mo file"
    );
    let mut paths = std::collections::BTreeSet::new();
    for path in [
        Some(&args.mjcf),
        args.profile.as_ref(),
        Some(&args.output),
        args.visual_manifest.as_ref(),
        args.preview.as_ref(),
    ]
    .into_iter()
    .flatten()
    {
        ensure!(
            paths.insert(file_identity(path)?),
            "input and output files must be distinct"
        );
    }
    let raw = fs::read_to_string(&args.mjcf)?;
    let digest = format!("{:x}", Sha256::digest(raw.as_bytes()));
    let profile = match args.profile {
        Some(file) => serde_json::from_slice(&fs::read(file)?)?,
        None => Profile::default(),
    };
    let doc = Document::parse(&raw)?;
    let root = doc.root_element();
    let mut tree = Tree::read(root)?;
    let scene = scene::build(
        root,
        &mut tree,
        &profile,
        &digest,
        args.visual_manifest.is_some(),
    )?;
    let name = args
        .output
        .file_stem()
        .and_then(|x| x.to_str())
        .context("expected output package file")?;
    let text = modelica(name, &profile, &tree.data, &digest)?;
    if let (Some(out), Some(dir)) = (&args.preview, &args.mesh_dir) {
        ensure!(
            out.extension().is_some_and(|e| e == "glb"),
            "expected a .glb output"
        );
        let bytes = preview::bake(root, &tree, dir)?;
        fs::write(out, bytes)?;
    }
    fs::write(args.output, text)?;
    if let Some(file) = args.visual_manifest {
        fs::write(file, serde_json::to_string_pretty(&scene)? + "\n")?;
    }
    Ok(())
}
