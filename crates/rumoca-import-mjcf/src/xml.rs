// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Native MJCF front end for standalone entity imports.
use crate::numbers;
use anyhow::{Context, Result, bail, ensure};
use attributes::Defaults;
use geometry::Assets;
use glam::DVec3;
use roxmltree::{Document, Node};
use rumoca_import_robot::{
    assembly::{Assembly, Joint, Link, Pose, Shape},
    assets::Roots,
    numbers::{parse, real},
    orientation,
    report::Report,
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::{Path, PathBuf},
};

mod attributes;
mod drives;
mod geometry;
mod inertia;
mod sensors;

struct Includes<'a> {
    roots: &'a Roots,
    seen: BTreeSet<PathBuf>,
    report: Report,
}

impl Includes<'_> {
    fn contents(&mut self, uri: &str, base: &Path, depth: u16) -> Result<String> {
        let path = self.roots.resolve(Some(base), uri)?;
        ensure!(
            self.seen.insert(path.clone()),
            "cycle or duplicate include of {uri}"
        );
        let src = fs::read_to_string(&path)?;
        let expanded = self.expand(
            &src,
            path.parent().context("missing include directory")?,
            depth,
        )?;
        let child = Document::parse(&expanded)?;
        Ok(child
            .root_element()
            .children()
            .filter(Node::is_element)
            .map(|e| &expanded[e.range()])
            .collect())
    }

    fn expand(&mut self, src: &str, base: &Path, depth: u16) -> Result<String> {
        ensure!(depth < 64, "include nesting exceeds 64");
        let doc = Document::parse(src)?;
        let mut text = String::new();
        let mut at = 0;
        for n in doc.descendants().filter(|n| n.has_tag_name("include")) {
            text.push_str(
                src.get(at..n.range().start)
                    .context("nested include element")?,
            );
            let uri = n.attribute("file").unwrap_or_default();
            match self.contents(uri, base, depth + 1) {
                Ok(children) => text.push_str(&children),
                Err(e) => self.report.error(
                    "mjcf.include",
                    uri,
                    format!("Skipped include. {e:#}"),
                    "Check the include path, allowed asset roots, XML and dependency cycles.",
                ),
            }
            at = n.range().end;
        }
        text.push_str(&src[at..]);
        Ok(text)
    }
}

pub(super) fn read(path: &Path, roots: &Roots) -> Result<Assembly> {
    let file = path.canonicalize()?;
    let base = file.parent().context("missing source directory")?;
    let src = fs::read_to_string(&file)?;
    let mut includes = Includes {
        roots,
        seen: BTreeSet::from([file.clone()]),
        report: Report::default(),
    };
    let expanded = includes.expand(&src, base, 0)?;
    let mut robot = parse_mjcf(&expanded).with_context(|| {
        includes
            .report
            .findings
            .first()
            .map(ToString::to_string)
            .unwrap_or_else(|| format!("reading {}", file.display()))
    })?;
    robot.report.findings.splice(..0, includes.report.findings);
    Ok(robot)
}

// Two MJCFs can name different files "part.obj". Resolve each mesh while
// its source's asset roots are still isolated, including collision geometry.
pub(super) fn bind_meshes(robot: &mut Assembly, roots: &Roots, visuals_only: bool) -> Result<()> {
    for link in &mut robot.links {
        let parts = link.visuals.iter_mut().chain(
            link.collisions
                .iter_mut()
                .filter(|_| !visuals_only)
                .map(|c| &mut c.part),
        );
        for part in parts {
            let Shape::Mesh(mesh) = &mut part.shape else {
                continue;
            };
            match roots.resolve(None, &mesh.uri) {
                Ok(path) => {
                    mesh.uri = path
                        .into_os_string()
                        .into_string()
                        .map_err(|_| anyhow::anyhow!("mesh path requires UTF-8"))?
                }
                Err(e) => {
                    robot.report.error(
                        "mjcf.asset",
                        &part.name,
                        e.to_string(),
                        "Check the source's meshdir or provide --asset-root.",
                    );
                    mesh.uri.clear();
                }
            }
        }
    }
    Ok(())
}

struct Parser {
    d: Defaults,
    assets: Assets,
    robot: Assembly,
    limits: BTreeMap<String, [f64; 2]>,
    sites: sensors::Sites,
}

impl Parser {
    fn joint(&mut self, n: Node<'_, '_>, l: &mut Link) -> Result<()> {
        let a = self.d.fields(n)?;
        let kind = a.get("type").unwrap_or("hinge");
        if n.has_tag_name("freejoint") || kind == "free" {
            ensure!(l.parent.is_none(), "free joint below a moving body");
            self.robot.fixed_base = false;
            return Ok(());
        }
        ensure!(kind == "hinge", "unsupported {kind} joint");
        if l.parent.is_none() {
            let root = Link {
                name: format!("{}_mount", l.name),
                ..Link::default()
            };
            l.parent = Some(root.name.clone());
            self.robot.links.push(root);
        }
        let name = a
            .get("name")
            .map(String::from)
            .unwrap_or_else(|| format!("{}_hinge", l.name));
        let mut j = Joint::new(name.clone(), DVec3::from(a.array("axis", [0., 0., 1.])?))?;
        j.pivot = a.xyz("pos")?;
        j.position = a.number("ref", 0.)? * self.d.angle;
        j.range = a.range("")?.map(|r| r.map(|x| x * self.d.angle));
        j.damping = a.number("damping", 0.)?;
        j.armature = a.number("armature", 0.)?;
        if a.number("stiffness", 0.)? != 0. || a.number("frictionloss", 0.)? != 0. {
            self.robot.report.warn(
                "mjcf.passive",
                &name,
                "Retained only viscous damping.",
                "Supply Coulomb friction and spring forces in the Modelica controller.",
            );
        }
        if let Some(force) = a.range("actuatorfrc")? {
            self.limits.insert(name, force);
        }
        j.remove_reference(&mut l.mount);
        l.joint = Some(j);
        Ok(())
    }

    fn body(&mut self, n: Node<'_, '_>, parent: Option<String>, frame: Pose) -> Result<String> {
        let name = n
            .attribute("name")
            .map(String::from)
            .unwrap_or_else(|| format!("link_{}", self.robot.links.len()));
        let mut l = Link {
            name: name.clone(),
            parent,
            ..Link::default()
        };
        match self.d.fields(n).and_then(|a| self.d.pose(&a)) {
            Ok(p) => l.mount = frame.then(p),
            Err(e) => self.robot.report.error(
                "mjcf.body",
                &name,
                format!("{e:#}"),
                "Provide a valid body pose.",
            ),
        }
        let mut joints = n
            .children()
            .filter(|x| x.has_tag_name("joint") || x.has_tag_name("freejoint"));
        if let Some(first) = joints.next()
            && let Err(e) = self.joint(first, &mut l)
        {
            self.robot.report.error(
                "mjcf.joint",
                &name,
                e.to_string(),
                "The joint is locked. Check type and limits.",
            );
        }
        if joints.next().is_some() {
            self.robot.report.error(
                "mjcf.multiple",
                &name,
                "Only the first joint on this link is active.",
                "Split consecutive hinges into separate bodies.",
            );
        }
        if let Err(e) = self
            .assets
            .geometry(n, &mut l, &self.d, &mut self.robot.report)
        {
            self.robot.report.error(
                "mjcf.inertial",
                &name,
                format!("{e:#}"),
                "Check mass, geometry and inertia.",
            );
        }
        self.robot.links.push(l);
        Ok(name)
    }

    fn visit(
        &mut self,
        n: Node<'_, '_>,
        parent: Option<String>,
        frame: Pose,
        depth: usize,
    ) -> Result<()> {
        ensure!(depth < 256, "excessive MJCF body nesting");
        for c in n.children().filter(Node::is_element) {
            match c.tag_name().name() {
                "frame" => self.visit(
                    c,
                    parent.clone(),
                    frame.then(self.d.pose(&self.d.fields(c)?)?),
                    depth + 1,
                )?,
                "body" => {
                    let name = self.body(c, parent.clone(), frame)?;
                    self.visit(c, Some(name), Pose::IDENTITY, depth + 1)?;
                }
                "site" | "camera" => {
                    self.sites
                        .mount(c, parent.as_deref(), frame, &self.d, &mut self.robot)
                }
                "geom" if n.has_tag_name("frame") => self.robot.report.warn(
                    "mjcf.frame",
                    "geom",
                    "Skipped geometry nested in a frame.",
                    "Move the geometry to its body with a composed pose.",
                ),
                "composite" | "flexcomp" | "replicate" | "attach" | "include" => {
                    self.robot.report.error(
                        "mjcf.element",
                        c.tag_name().name(),
                        "This element requires source expansion.",
                        "Expand it into explicit bodies before import.",
                    )
                }
                _ => {}
            }
        }
        Ok(())
    }
}

fn set_home(robot: &mut Assembly, key: Node<'_, '_>) -> Result<()> {
    let Some(values) = key.attribute("qpos") else {
        return Ok(());
    };
    let q = numbers(values)?;
    let start = if robot.fixed_base { 0 } else { 7 };
    let n = robot.links.iter().filter(|l| l.joint.is_some()).count();
    ensure!(
        q.len() == start + n,
        "expected {} positions in the home keyframe, got {}",
        start + n,
        q.len()
    );
    if start > 0 {
        let root = robot.links.first_mut().context("missing root")?;
        root.mount = Pose {
            position: DVec3::from_slice(&q[..3]),
            rotation: orientation(q[3..7].try_into()?)?,
        };
    }
    for (j, x) in robot
        .links
        .iter_mut()
        .filter_map(|l| l.joint.as_mut())
        .zip(&q[start..])
    {
        j.position = *x;
    }
    Ok(())
}

fn model_options(root: Node<'_, '_>, robot: &mut Assembly) -> Result<()> {
    let option = root.children().find(|v| v.has_tag_name("option"));
    robot.gravity = Some(
        option
            .and_then(|o| o.attribute("gravity"))
            .map(parse)
            .transpose()?
            .unwrap_or([0., 0., -9.81]),
    );
    robot.step = Some(
        option
            .and_then(|o| o.attribute("timestep"))
            .map(real)
            .transpose()?
            .unwrap_or(0.002),
    );
    for n in root.descendants().filter(|n| n.has_tag_name("plugin")) {
        let name = n
            .attribute("plugin")
            .or_else(|| n.attribute("instance"))
            .unwrap_or("plugin");
        robot.report.warn(
            "mjcf.plugin",
            name,
            "Native plugins are not executed.",
            "Provide an equivalent Modelica block for this plugin.",
        );
    }
    for n in root.children().filter(Node::is_element) {
        match n.tag_name().name() {
            "tendon" | "flex" | "deformable" | "custom" => robot.report.warn(
                "mjcf.extension",
                n.tag_name().name(),
                "Skipped a non-rigid subsystem.",
                "Add a Modelica subsystem for this element.",
            ),
            _ => {}
        }
    }
    Ok(())
}

/// Parse an already expanded MJCF string. Use the file importer for includes.
pub fn parse_mjcf(text: &str) -> Result<Assembly> {
    let document = Document::parse(text)?;
    let root = document.root_element();
    ensure!(root.has_tag_name("mujoco"), "expected <mujoco>");
    let d = Defaults::load(root)?;
    let mut robot = Assembly {
        fixed_base: true,
        self_collision: true,
        ..Assembly::default()
    };
    model_options(root, &mut robot)?;
    let assets = Assets::collect(root, &d, &mut robot.report);
    let mut parser = Parser {
        d,
        assets,
        robot,
        limits: BTreeMap::new(),
        sites: Default::default(),
    };
    for world in root.children().filter(|n| n.has_tag_name("worldbody")) {
        parser.visit(world, None, Pose::IDENTITY, 0)?;
    }
    let mut robot = parser.robot;
    if robot.links.is_empty() {
        bail!("no bodies under worldbody")
    }
    sensors::connect(root, &parser.sites, &mut robot);
    drives::constraints(&mut robot, root);
    drives::apply(&mut robot, root, &parser.d, &parser.limits);
    let keys = root.descendants().filter(|n| n.has_tag_name("key"));
    if let Some(key) = keys
        .clone()
        .find(|n| n.attribute("name") == Some("home"))
        .or_else(|| keys.into_iter().next())
        && let Err(e) = set_home(&mut robot, key)
    {
        robot.report.error(
            "mjcf.key",
            "home",
            e.to_string(),
            "Check free pose and tree-order joint coordinates.",
        );
    }
    Ok(robot)
}
