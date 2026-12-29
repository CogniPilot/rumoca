//! Render-coverage CI for every built-in code-gen target (SPEC_0034 GAL-012:
//! real fixtures, never skip-and-mark-covered).
//!
//! Each target's `[[files]]` render through [`rumoca::render_target_files`] —
//! the in-memory twin of `compile --target` — so CI exercises the exact CLI
//! path: capability validation plus the name-dispatched renderers
//! (`wgsl-ode`, `galec`, `embedded-c-galec`) that the generic DAE-JSON
//! template context cannot reach. Targets that declare
//! `continuous_states = false` (the GALEC-derived targets) render against a
//! dedicated fixed-sample discrete fixture; every other target keeps the
//! continuous fixture. No target is skipped.
//!
//! # Support partials
//!
//! Not every bundled template renders a product file. A **support partial**
//! (`[[partials]]` in `target.toml`) renders none by definition: it exists to
//! be `import`ed, `include`d, or `extends`ed, and rendering it standalone
//! yields nothing. "Every bundled template must be a `[[files]]` entry" is
//! therefore the wrong invariant; the right one, checked here, is that every
//! bundled template is declared exactly once — as a `[[files]]` artifact or as
//! a `[[partials]]` support partial — and that the two sets are disjoint. That
//! keeps render coverage total (no template goes unclassified) without a
//! per-file carve-out.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::PathBuf;

use quick_xml::Reader;
use quick_xml::events::Event;
use rumoca::{CompilationResult, Compiler, render_target_files};
use rumoca_compile::codegen::targets::{
    RenderedTargetFile, TargetManifest, TargetTemplateIr, parse_target_manifest,
};
use rumoca_phase_codegen::templates;
use rumoca_phase_codegen::templates::BuiltinTemplateRole;

const SMOKE_MODEL: &str = "Smoke";
const SMOKE_SOURCE: &str = r#"
model Smoke
  Real x(start = 1);
  parameter Real k = 2;
equation
  der(x) = -k * x;
end Smoke;
"#;

/// Fixed-sample discrete fixture for targets that reject continuous states:
/// a parameter, a `pre()` state, an output, and one `when sample(...)` clock.
const DISCRETE_SMOKE_MODEL: &str = "DiscreteSmoke";
const DISCRETE_SMOKE_SOURCE: &str = r#"
model DiscreteSmoke
  constant Real samplePeriod = 0.1;
  parameter Real gain = 2.0;
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    y = gain * (pre(y) + 1.0);
  end when;
end DiscreteSmoke;
"#;

/// One evaluation determines every value of this model.
const STATELESS_SMOKE_MODEL: &str = "StatelessSmoke";
const STATELESS_SMOKE_SOURCE: &str = r#"
model StatelessSmoke
  input Real u(start = 1.0);
  parameter Real gain = 2.0;
  output Real y;
equation
  y = gain * u;
end StatelessSmoke;
"#;

/// Every way to write `fixed`: on a scalar, on all elements, per element, and
/// on a parameter that an initial equation determines.
const FIXED_MODEL: &str = "Fixed";
const FIXED_SOURCE: &str = r#"
model Fixed
  input Real u(fixed = false);
  Real x(start = 1, fixed = false);
  Real a[2](each start = 1, each fixed = false);
  Real b[2](start = {1, 2}, fixed = {true, false});
  parameter Real p(start = 2, fixed = false);
equation
  der(x) = u;
  der(a) = {u, u};
  der(b) = {u, u};
initial equation
  p = 5;
end Fixed;
"#;

/// A vector, a matrix and a protected vector, for the place of array dimensions.
const ARRAYS_MODEL: &str = "Arrays";
const ARRAYS_SOURCE: &str = r#"
model Arrays
  Real a[2](each start = 1);
  Real c[2, 3];
  parameter Real k[2] = {1, 2};
protected
  Real h[2];
equation
  der(a) = -k;
  c = fill(1.0, 2, 3);
  h = 2 * a;
end Arrays;
"#;

/// An array with a value for all its elements, and a protected variable.
const EACH_MODEL: &str = "Each";
const EACH_SOURCE: &str = r#"
model Each
  Real a[2](each start = 1, each nominal = 2);
  Real b[2](start = {1, 2});
protected
  Real h;
equation
  der(a) = -b;
  der(b) = a;
  h = a[1];
end Each;
"#;

const FUNCTIONS_MODEL: &str = "Functions";
const FUNCTIONS_SOURCE: &str = r#"
package Lib
  function scale
    input Real x;
    output Real y;
  protected
    Real k = 2;
  algorithm
    y := k * x;
  end scale;
  function total
    input Real v[3];
    output Real s;
  algorithm
    s := 0;
    for i in 1:3 loop
      if v[i] > 0 then
        s := s + v[i];
      end if;
    end for;
  end total;
end Lib;
model Functions
  Real x(start = 1);
  Real z;
equation
  der(x) = -Lib.scale(x);
  z = Lib.total({x, 2 * x, 3});
end Functions;
"#;

/// A compiled smoke model plus the name the CLI would render it under.
struct Fixture {
    model_name: &'static str,
    compiled: CompilationResult,
}

fn compile_fixture(model_name: &'static str, source: &str) -> Fixture {
    let compiled = Compiler::new()
        .model(model_name)
        .compile_str(source, &format!("{model_name}.mo"))
        .unwrap_or_else(|err| panic!("compile template target fixture {model_name}: {err}"));
    Fixture {
        model_name,
        compiled,
    }
}

/// The render fixtures, compiled once for the whole target sweep.
struct Fixtures {
    continuous: Fixture,
    discrete: Fixture,
    stateless: Fixture,
}

impl Fixtures {
    fn compile() -> Self {
        Self {
            continuous: compile_fixture(SMOKE_MODEL, SMOKE_SOURCE),
            discrete: compile_fixture(DISCRETE_SMOKE_MODEL, DISCRETE_SMOKE_SOURCE),
            stateless: compile_fixture(STATELESS_SMOKE_MODEL, STATELESS_SMOKE_SOURCE),
        }
    }

    /// A target that declares it cannot take continuous states renders
    /// against the discrete fixture, or against the stateless one when it
    /// takes no clocks either; everything else keeps the continuous one.
    /// Driven by the manifest capabilities, not by target name, so new
    /// targets of either kind are routed automatically.
    fn for_manifest(&self, manifest: &TargetManifest) -> &Fixture {
        let capabilities = manifest.capabilities.as_ref();
        let no_states =
            capabilities.is_some_and(|capabilities| capabilities.continuous_states == Some(false));
        let no_clocks = capabilities.is_some_and(|capabilities| capabilities.clocks == Some(false));
        match (no_states, no_clocks) {
            (true, true) => &self.stateless,
            (true, false) => &self.discrete,
            (false, _) => &self.continuous,
        }
    }
}

fn codegen_template_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../crates/rumoca-phase-codegen/src/templates")
}

fn discovered_codegen_template_dirs() -> BTreeSet<String> {
    fs::read_dir(codegen_template_root())
        .expect("read codegen template root")
        .filter_map(Result::ok)
        .map(|entry| entry.path())
        .filter(|path| path.is_dir())
        .map(|path| {
            path.file_name()
                .expect("template directory should have a name")
                .to_string_lossy()
                .to_string()
        })
        .collect()
}

#[test]
fn builtin_template_targets_render_or_are_explicit_readiness_zero_manifests() {
    let fixtures = Fixtures::compile();
    let builtin_names = templates::builtin_targets()
        .iter()
        .map(|target| target.name.to_string())
        .collect::<BTreeSet<_>>();

    assert_eq!(
        discovered_codegen_template_dirs(),
        builtin_names,
        "every codegen template directory must be registered as a built-in target"
    );

    let coverage = render_builtin_template_targets(&fixtures);

    assert!(
        coverage.rendered_targets.contains(&"c-ode"),
        "c-ode must be covered by target render CI"
    );
    assert!(
        coverage.rendered_targets.contains(&"galec"),
        "galec must be covered by target render CI (GAL-012)"
    );
    assert!(coverage.rendered_targets.contains(&"fmi2"));
    assert!(coverage.rendered_targets.contains(&"fmi3"));
    assert!(
        coverage.manifest_only_targets.is_empty(),
        "built-in targets must emit artifacts, found manifest-only targets: {:?}",
        coverage.manifest_only_targets
    );
    // Support partials are the only bundled templates the sweep does not
    // render as a product file, and they are exempt because a manifest
    // declares them so — not because CI skips them.
    assert_eq!(
        coverage.support_partials,
        vec![
            "base-modelica:functions.jinja".to_string(),
            "c-ode:library_functions.c.jinja".to_string(),
            "cuda-ode:cooperative_factor.cu.jinja".to_string(),
            "cuda-ode:device_support.cu.jinja".to_string(),
            "cuda-ode:map_dispatch.json.jinja".to_string(),
            "embedded-c-galec:solve_c.jinja".to_string(),
            "embedded-c-galec:symbols.jinja".to_string(),
            "fmi3:dae_mode.jinja".to_string(),
            "fmi3:loop_program.c.jinja".to_string(),
            "fmi3:matrix_product.jinja".to_string(),
            "fmi3:me_projection.jinja".to_string(),
            "fmi3:ordered_arithmetic.c.jinja".to_string(),
            "fmi3:owner_definition.c.jinja".to_string(),
            "fmi3:packed_symmetric_product.c.jinja".to_string(),
            "fmi3:panel_cholesky.c.jinja".to_string(),
            "fmi3:rank_update.c.jinja".to_string(),
            "fmi3:scalar_events.jinja".to_string(),
            "fmi3:scalar_kernel.jinja".to_string(),
            "fmi3:state_serialization.jinja".to_string(),
            "fmi3:step_math.jinja".to_string(),
            "fmi3:total_tangent.jinja".to_string(),
            "fmi3:typed_arithmetic.jinja".to_string(),
            "fmi3:typed_functions.jinja".to_string(),
            "fmi3:typed_tensors.jinja".to_string(),
            "fmi3:unilateral_prefix.c.jinja".to_string(),
            "rust-fixed-ode:events.rs".to_string(),
            "rust-ode:library_functions.rs.jinja".to_string(),
            "rust-ode:typed_owners.rs.jinja".to_string(),
            "wgsl-ode:typed_functions.jinja".to_string(),
        ],
        "the declared support partials changed"
    );
}

#[test]
fn fmi_terminal_files_include_only_nonempty_signals() {
    use rumoca_core::VarName;
    use rumoca_core::simulation_terminal::TERMINALS_FILE;

    let source = r#"
        package Rumoca
          package Simulation
            package Core
              partial connector PartialComponent
                constant Integer version;
              end PartialComponent;

              connector CommandedSlot
                extends PartialComponent(version=1);
                parameter Integer n=0;
                input Real u[n];
              end CommandedSlot;

              connector RenderedPort
                extends PartialComponent(version=2);
                parameter Integer maxLinks=0;
                output Real position[3];
                output Real linkPose[maxLinks,7];
              end RenderedPort;
            end Core;
          end Simulation;
        end Rumoca;

        model EmptyCommand
          Rumoca.Simulation.Core.CommandedSlot commanded;
          output Real y;
        equation
          der(y) = -y;
        end EmptyCommand;

        model EmptyLinks
          Rumoca.Simulation.Core.RenderedPort rendered;
          Real x(start=1, fixed=true);
        equation
          der(x) = -x;
          rendered.position = {x, 0, 0};
        end EmptyLinks;
    "#;
    let empty = compile_fixture("EmptyCommand", source);
    let mut mixed = compile_fixture("EmptyLinks", source);
    let targets = ["fmi3", "fmi-ls-wasm-kernel"];
    for target in targets {
        let empty_files = render_target_files(&empty.compiled, empty.model_name, target, None)
            .unwrap_or_else(|err| panic!("{target} should export empty command: {err:#}"));
        assert!(!empty_files.iter().any(|file| file.path == TERMINALS_FILE));

        let mixed_files = render_target_files(&mixed.compiled, mixed.model_name, target, None)
            .unwrap_or_else(|err| panic!("{target} should export empty links: {err:#}"));
        let xml = &mixed_files
            .iter()
            .find(|file| file.path == TERMINALS_FILE)
            .expect("nonempty terminal file")
            .content;
        assert!(xml.contains("variableName=\"rendered.position\""), "{xml}");
        assert!(!xml.contains("linkPose"), "{xml}");
    }

    let terminal = &mut mixed.compiled.flat.terminal_declarations[0];
    assert_eq!(terminal.members.len(), 1);
    terminal.members[0].variable = VarName::new("missing_position");
    for target in targets {
        let err = render_target_files(&mixed.compiled, mixed.model_name, target, None)
            .expect_err("a missing nonempty member must be refused");
        assert!(format!("{err:#}").contains("member `position` has no FMI variable"));
    }
}

#[test]
fn direct_wasm_accepts_continuous_states_but_rejects_clocks() {
    let model = compile_fixture(SMOKE_MODEL, SMOKE_SOURCE);
    render_target_files(&model.compiled, SMOKE_MODEL, "fmi-ls-wasm", None)
        .expect("the direct emitter supports continuous states");
    let clock = compile_fixture(DISCRETE_SMOKE_MODEL, DISCRETE_SMOKE_SOURCE);
    let err = render_target_files(&clock.compiled, DISCRETE_SMOKE_MODEL, "fmi-ls-wasm", None)
        .expect_err("sample clocks require a different target");
    assert!(
        format!("{err:#}").contains("unsupported-feature:clocks"),
        "{err:#}"
    );
}

#[test]
fn removed_targets_are_rejected_before_rendering() {
    let fixture = compile_fixture(SMOKE_MODEL, SMOKE_SOURCE);
    for target in [
        "casadi-mx",
        "casadi-solve",
        "casadi-sx",
        "c-solve",
        "cranelift-solve-jit",
        "cuda-c",
        "cuda-nvrtc-solve-jit",
        "jax",
        "jax-solve",
        "julia-mtk",
        "modelica",
        "onnx",
        "rust-fixed-solve",
        "rust-solve",
        "symforce",
        "sympy",
        "wgsl-rhs",
        "wgsl-solve",
    ] {
        let error = render_target_files(&fixture.compiled, fixture.model_name, target, None)
            .expect_err("removed target must not render");
        let message = format!("{error:#}");
        assert!(
            message.to_ascii_lowercase().contains("unknown target"),
            "removed target `{target}` did not fail as an unknown target: {message}"
        );
    }
}

#[test]
fn fmi_targets_render_the_checked_continuous_fixture() {
    let fixture = compile_fixture(SMOKE_MODEL, SMOKE_SOURCE);
    for target in ["fmi2", "fmi3"] {
        let files = render_target_files(&fixture.compiled, fixture.model_name, target, None)
            .unwrap_or_else(|error| panic!("{target} must render: {error:#}"));
        assert!(files.iter().any(|file| file.path == "modelDescription.xml"));
    }
}

/// `fixed` is stored per element, so a template that tests whether it is set
/// prints `fixed = true` for `fixed = false`. A parameter with `fixed = false`
/// also keeps its start value as a guess, not as a binding (MLS §4.4.4).
/// Base Modelica writes a value for all elements of an array with `fill`.
#[test]
fn modelica_targets_print_the_value_of_fixed() {
    let fixture = compile_fixture(FIXED_MODEL, FIXED_SOURCE);
    for (target, all_elements) in [
        (
            "flat-modelica",
            "a(start = fill(1, 2), each fixed = false);",
        ),
        (
            "base-modelica",
            "a[2](start = fill(1, 2), fixed = fill(false, 2));",
        ),
    ] {
        let files = render_target_files(&fixture.compiled, fixture.model_name, target, None)
            .unwrap_or_else(|error| panic!("{target} must render: {error:#}"));
        let text = &files[0].content;
        for expected in [
            "u(fixed = false);",
            "x(start = 1, fixed = false);",
            all_elements,
            "(start = {1, 2}, fixed = {true, false});",
            "p(start = 2, fixed = false);",
        ] {
            assert!(
                text.contains(expected),
                "{target} must print `{expected}`:\n{text}"
            );
        }
    }
}

/// Base Modelica has one place for array dimensions, after the component name:
/// the component clause takes none after the type (MCP-0031, grammar.md, B24).
#[test]
fn base_modelica_puts_array_dimensions_after_the_name() {
    let fixture = compile_fixture(ARRAYS_MODEL, ARRAYS_SOURCE);
    let files = render_target_files(&fixture.compiled, fixture.model_name, "base-modelica", None)
        .unwrap_or_else(|error| panic!("base-modelica must render: {error:#}"));
    let text = &files[0].content;
    for expected in ["Real a[2](", "Real c[2, 3](", "Real k[2](", "Real h[2]("] {
        assert!(
            text.contains(expected),
            "base-modelica must print `{expected}`:\n{text}"
        );
    }
    assert!(
        !text.contains("Real["),
        "base-modelica must not put dimensions after the type:\n{text}"
    );
}

/// The Base Modelica grammar has neither `each` in a modification nor a
/// `protected` section (MCP-0031, grammar.md, B25 and B22).
#[test]
fn base_modelica_has_no_each_and_no_protected_section() {
    let fixture = compile_fixture(EACH_MODEL, EACH_SOURCE);
    let files = render_target_files(&fixture.compiled, fixture.model_name, "base-modelica", None)
        .unwrap_or_else(|error| panic!("base-modelica must render: {error:#}"));
    let text = &files[0].content;
    for expected in [
        "start = fill(1, 2), nominal = fill(2, 2)",
        "start = {1, 2}",
        "Real h",
    ] {
        assert!(
            text.contains(expected),
            "base-modelica must print `{expected}`:\n{text}"
        );
    }
    for rejected in ["each ", "protected"] {
        assert!(
            !text.contains(rejected),
            "base-modelica must not print `{rejected}`:\n{text}"
        );
    }
}

/// A Base Modelica document starts with the version header and holds one
/// package, with the model of the same name as its last class (MCP-0031,
/// grammar.md, start rule).
#[test]
fn base_modelica_writes_the_version_header_and_package() {
    let fixture = compile_fixture(ARRAYS_MODEL, ARRAYS_SOURCE);
    let files = render_target_files(&fixture.compiled, fixture.model_name, "base-modelica", None)
        .unwrap_or_else(|error| panic!("base-modelica must render: {error:#}"));
    let text = &files[0].content;
    assert!(
        text.starts_with("//! base 0.1.0\npackage 'Arrays'\nmodel 'Arrays'\n"),
        "base-modelica must start with the version header and package:\n{text}"
    );
    assert!(
        text.trim_end().ends_with("end 'Arrays';\nend 'Arrays';"),
        "base-modelica must end the model and the package:\n{text}"
    );
}

/// The galec target renders a non-empty `<Model>.alg` (typed-printer output
/// with the mandatory block methods) and a well-formed Algorithm Code
/// `manifest.xml` for the discrete fixture, through the real CLI path.
#[test]
fn galec_target_renders_alg_and_wellformed_manifest_for_discrete_fixture() {
    let fixture = compile_fixture(DISCRETE_SMOKE_MODEL, DISCRETE_SMOKE_SOURCE);
    let files = render_target_files(&fixture.compiled, fixture.model_name, "galec", None)
        .expect("galec target should render the discrete smoke fixture");

    // The galec target renders the eFMU AlgorithmCode/ container layout plus
    // the root `__content.xml` registry through the declarative checksum web
    // (contract §9 WI-5).
    let alg = find_rendered_file(&files, &format!("AlgorithmCode/{DISCRETE_SMOKE_MODEL}.alg"));
    assert!(
        alg.content.contains("method DoStep"),
        "galec .alg output must contain the DoStep method:\n{}",
        alg.content
    );

    let manifest = find_rendered_file(&files, "AlgorithmCode/manifest.xml");
    assert!(
        !manifest.content.trim().is_empty(),
        "galec manifest.xml must not be empty"
    );
    let root = assert_well_formed_xml(&manifest.content);
    assert_eq!(
        root, "Manifest",
        "Algorithm Code manifest root element must be <Manifest>"
    );

    // The web-injected representation checksum flows into `__content.xml`: it
    // is the SHA-1 of the exact rendered manifest bytes (GAL-021, no placeholder).
    let content = find_rendered_file(&files, "__content.xml");
    let manifest_sha1 = rumoca::sha1_hex(manifest.content.as_bytes());
    assert!(
        content
            .content
            .contains(&format!("checksum=\"{manifest_sha1}\"")),
        "__content.xml must carry the SHA-1 of the rendered manifest.xml:\n{}",
        content.content
    );
}

/// The generic capability gate (GAL-006) rejects a continuous model on the
/// same real render path — the discrete-fixture routing above must never
/// paper over that gate.
#[test]
fn galec_target_rejects_continuous_fixture_via_capability_gate() {
    let fixture = compile_fixture(SMOKE_MODEL, SMOKE_SOURCE);
    let error = render_target_files(&fixture.compiled, fixture.model_name, "galec", None)
        .expect_err("galec must reject the continuous smoke fixture");
    let message = format!("{error:#}");
    assert!(
        message.contains("unsupported-feature:continuous_states"),
        "expected the generic continuous_states capability diagnostic, got: {message}"
    );
}

fn find_rendered_file<'a>(files: &'a [RenderedTargetFile], path: &str) -> &'a RenderedTargetFile {
    files
        .iter()
        .find(|file| file.path == path)
        .unwrap_or_else(|| {
            let paths = files
                .iter()
                .map(|file| file.path.as_str())
                .collect::<Vec<_>>();
            panic!("expected rendered file '{path}', got {paths:?}")
        })
}

/// Full event-scan well-formedness check; returns the root element name.
fn assert_well_formed_xml(xml: &str) -> String {
    let mut reader = Reader::from_str(xml);
    let mut root = None;
    loop {
        match reader.read_event() {
            Ok(Event::Eof) => break,
            Ok(Event::Start(element) | Event::Empty(element)) => {
                if root.is_none() {
                    root = Some(String::from_utf8_lossy(element.name().as_ref()).into_owned());
                }
            }
            Ok(_) => {}
            Err(err) => panic!("not well-formed XML: {err}\n{xml}"),
        }
    }
    root.expect("XML document has no root element")
}

struct TemplateTargetCoverage {
    rendered_targets: Vec<&'static str>,
    manifest_only_targets: Vec<&'static str>,
    /// `target:path` of every declared support partial seen in the sweep.
    support_partials: Vec<String>,
}

fn render_builtin_template_targets(fixtures: &Fixtures) -> TemplateTargetCoverage {
    let mut coverage = TemplateTargetCoverage {
        rendered_targets: Vec::new(),
        manifest_only_targets: Vec::new(),
        support_partials: Vec::new(),
    };
    for target in templates::builtin_targets() {
        render_builtin_template_target(fixtures, target, &mut coverage);
    }
    coverage
}

fn render_builtin_template_target(
    fixtures: &Fixtures,
    target: &'static templates::BuiltinTarget,
    coverage: &mut TemplateTargetCoverage,
) {
    let manifest = parse_target_manifest(target.manifest)
        .unwrap_or_else(|err| panic!("target {} manifest should parse: {err}", target.name));
    assert_target_manifest_metadata(target, &manifest);
    if manifest.files.is_empty() {
        assert_manifest_only_target(target, &manifest);
        coverage.manifest_only_targets.push(target.name);
        return;
    }
    let fixture = fixtures.for_manifest(&manifest);
    assert_template_declarations(target, &manifest, &mut coverage.support_partials);
    render_manifest_target_files(fixture, target, &manifest);
    coverage.rendered_targets.push(target.name);
}

fn assert_target_manifest_metadata(target: &templates::BuiltinTarget, manifest: &TargetManifest) {
    assert_eq!(manifest.name.as_deref(), Some(target.name));
    assert!(
        manifest.readiness_level.is_some(),
        "target {} must declare readiness_level explicitly",
        target.name
    );
    if target.name == "c-ode" {
        assert_eq!(manifest.ir, TargetTemplateIr::Solve);
    }
}

fn assert_manifest_only_target(target: &templates::BuiltinTarget, manifest: &TargetManifest) {
    assert_eq!(manifest.readiness_level, Some(0));
    assert!(
        target.templates.is_empty(),
        "manifest-only readiness-0 target {} must not contain unrendered template files",
        target.name
    );
}

/// Render every `[[files]]` entry through the real CLI path (capability
/// validation, path templates, name-dispatched renderers) and assert each
/// rendered file is non-empty.
fn render_manifest_target_files(
    fixture: &Fixture,
    target: &'static templates::BuiltinTarget,
    manifest: &TargetManifest,
) {
    let files = render_target_files(&fixture.compiled, fixture.model_name, target.name, None)
        .unwrap_or_else(|err| {
            panic!(
                "target {} must render against the {} fixture: {err:#}",
                target.name, fixture.model_name
            )
        });
    let omitted = manifest
        .files
        .iter()
        .filter(|entry| entry.omit_if_empty && !files.iter().any(|file| file.path == entry.path))
        .count();
    assert_eq!(
        files.len() + omitted,
        manifest.files.len(),
        "target {} rendered a different file count than its manifest declares",
        target.name,
    );
    for file in &files {
        assert!(
            !file.path.is_empty(),
            "target {} rendered an empty output path",
            target.name
        );
        assert!(
            !file.content.trim().is_empty(),
            "target {} rendered empty content for {}",
            target.name,
            file.path
        );
    }
}

/// Every bundled template is declared exactly once, and the two declarations
/// are disjoint: a `[[files]]` artifact renders one product file, a
/// `[[partials]]` support partial renders none.
///
/// A support partial must NOT appear in `[[files]]` — that is what makes it a
/// partial — so this is the check that replaces "every bundled template is a
/// `[[files]]` entry". It is total: an undeclared template fails, a
/// double-declared template fails, and a declared-but-unbundled template
/// fails, for every target and every IR alike.
fn assert_template_declarations(
    target: &'static templates::BuiltinTarget,
    manifest: &TargetManifest,
    support_partials: &mut Vec<String>,
) {
    let artifacts = manifest
        .files
        .iter()
        .map(|file| file.template.as_str())
        .collect::<BTreeSet<_>>();
    let partials = manifest
        .partials
        .iter()
        .map(|partial| (partial.template.as_str(), partial.name.as_str()))
        .collect::<BTreeMap<_, _>>();

    for template in target.templates {
        match template.role {
            BuiltinTemplateRole::Artifact => assert!(
                artifacts.contains(template.path),
                "target {} bundles {} as an artifact, but no [[files]] entry renders it",
                target.name,
                template.path
            ),
            BuiltinTemplateRole::SupportPartial => {
                let shared_name = partials.get(template.path).unwrap_or_else(|| {
                    panic!(
                        "target {} bundles support partial {} without a [[partials]] \
                         declaration",
                        target.name, template.path
                    )
                });
                assert!(
                    !artifacts.contains(template.path),
                    "support partial {}/{} must not also be a [[files]] entry: it renders \
                     no product file",
                    target.name,
                    template.path
                );
                assert_eq!(
                    template.shared_name,
                    Some(*shared_name),
                    "support partial {}/{} must be published under its declared name",
                    target.name,
                    template.path
                );
                support_partials.push(format!("{}:{}", target.name, template.path));
            }
        }
    }

    for template in artifacts.iter().chain(partials.keys()) {
        assert!(
            target
                .templates
                .iter()
                .any(|bundled| &bundled.path == template),
            "target {} declares {template} but does not bundle it",
            target.name
        );
    }
    for file in &manifest.files {
        let Some(shared_as) = file.shared_as.as_deref() else {
            continue;
        };
        let bundled = target
            .templates
            .iter()
            .find(|bundled| bundled.path == file.template)
            .expect("declared artifact template must be bundled");
        assert_eq!(
            bundled.shared_name,
            Some(shared_as),
            "target {} must publish {} under its declared shared_as name",
            target.name,
            file.template
        );
    }
}

/// Copy a built-in target directory into a scratch directory so the external
/// (directory) target path can be exercised against a real bundle.
fn copy_builtin_target_dir(target: &str, into: &std::path::Path) -> PathBuf {
    let source = codegen_template_root().join(target);
    let dest = into.join(target);
    fs::create_dir_all(&dest).expect("create scratch target directory");
    for entry in fs::read_dir(&source).expect("read built-in target directory") {
        let entry = entry.expect("read built-in target entry");
        if entry.file_type().expect("stat entry").is_file() {
            fs::copy(entry.path(), dest.join(entry.file_name())).expect("copy target file");
        }
    }
    dest
}

/// A verbatim copy of a target directory keeps rendering: the copy's declared
/// partial resolves to the identical built-in text, so the resolution order
/// (shared names come from the built-in registry) changes nothing observable.
#[test]
fn copied_target_directory_with_an_unmodified_partial_still_renders() {
    let fixture = compile_fixture(DISCRETE_SMOKE_MODEL, DISCRETE_SMOKE_SOURCE);
    let scratch = tempfile::tempdir().expect("scratch dir");
    let dir = copy_builtin_target_dir("embedded-c-galec", scratch.path());

    let files = render_target_files(
        &fixture.compiled,
        fixture.model_name,
        dir.to_str().expect("utf-8 scratch path"),
        None,
    )
    .expect("verbatim copy of a built-in target must render");
    let builtin = render_target_files(
        &fixture.compiled,
        fixture.model_name,
        "embedded-c-galec",
        None,
    )
    .expect("built-in target must render");
    assert_eq!(
        files
            .iter()
            .map(|file| (file.path.clone(), file.content.clone()))
            .collect::<Vec<_>>(),
        builtin
            .iter()
            .map(|file| (file.path.clone(), file.content.clone()))
            .collect::<Vec<_>>(),
    );
}

/// The honest half of the shared-name resolution order: an external directory
/// cannot register or override a shared name, so a copied target whose partial
/// was edited must be REJECTED rather than silently rendered from the built-in
/// text. This is the trap the loader closes.
#[test]
fn copied_target_directory_with_an_edited_partial_is_rejected() {
    let fixture = compile_fixture(DISCRETE_SMOKE_MODEL, DISCRETE_SMOKE_SOURCE);
    let scratch = tempfile::tempdir().expect("scratch dir");
    let dir = copy_builtin_target_dir("embedded-c-galec", scratch.path());

    let partial = dir.join("symbols.jinja");
    let edited = fs::read_to_string(&partial)
        .expect("read copied partial")
        .replace(
            "\"self\", \"rumoca_galec_sign\"",
            "\"self\", \"gain\", \"rumoca_galec_sign\"",
        );
    fs::write(&partial, &edited).expect("write edited partial");

    let error = render_target_files(
        &fixture.compiled,
        fixture.model_name,
        dir.to_str().expect("utf-8 scratch path"),
        None,
    )
    .expect_err("an edited external partial must not silently no-op");
    let message = format!("{error:#}");
    assert!(
        message.contains("galec-c-symbols.jinja") && message.contains("silently"),
        "the rejection must name the shared partial and the silent no-op: {message}"
    );
}

/// An external directory that invents a shared name is rejected at load, not
/// deep inside a render as a missing template.
#[test]
fn external_target_directory_cannot_add_a_shared_name() {
    let fixture = compile_fixture(DISCRETE_SMOKE_MODEL, DISCRETE_SMOKE_SOURCE);
    let scratch = tempfile::tempdir().expect("scratch dir");
    let dir = copy_builtin_target_dir("embedded-c-galec", scratch.path());

    let manifest_path = dir.join("target.toml");
    let manifest = fs::read_to_string(&manifest_path)
        .expect("read copied manifest")
        .replace(
            "name = \"galec-c-symbols.jinja\"",
            "name = \"my-own-symbols.jinja\"",
        );
    fs::write(&manifest_path, &manifest).expect("write copied manifest");

    let error = render_target_files(
        &fixture.compiled,
        fixture.model_name,
        dir.to_str().expect("utf-8 scratch path"),
        None,
    )
    .expect_err("an invented shared name must be rejected at load");
    let message = format!("{error:#}");
    assert!(
        message.contains("my-own-symbols.jinja") && message.contains("built-in"),
        "the rejection must name the unknown shared name: {message}"
    );
}

/// The shared render-environment namespace is global and flat: one name, one
/// owning target manifest, resolved the same way for every target that
/// imports it. Pinning the inventory here keeps a new shared name a reviewed
/// decision rather than a side effect.
#[test]
fn shared_template_names_are_globally_unique_and_target_owned() {
    let mut owners = BTreeMap::<&str, String>::new();
    for shared in templates::shared_templates() {
        let owner = format!("{}/{}", shared.target, shared.path);
        assert!(
            owners.insert(shared.name, owner.clone()).is_none(),
            "shared render-environment name {} is declared more than once",
            shared.name
        );
        let manifest = parse_target_manifest(
            templates::builtin_target(shared.target)
                .expect("shared template must name a built-in target")
                .manifest,
        )
        .expect("owning target manifest should parse");
        let declared = manifest
            .partials
            .iter()
            .any(|partial| partial.template == shared.path && partial.name == shared.name)
            || manifest.files.iter().any(|file| {
                file.template == shared.path && file.shared_as.as_deref() == Some(shared.name)
            });
        assert!(
            declared,
            "{} must be declared by {owner}'s target.toml",
            shared.name
        );
    }
    assert_eq!(
        owners
            .iter()
            .map(|(name, owner)| format!("{name} <- {owner}"))
            .collect::<Vec<_>>(),
        vec![
            "algorithm-code-manifest.jinja <- galec/manifest.xml.jinja".to_string(),
            "algorithm-code-source.jinja <- galec/model.alg.jinja".to_string(),
            "c-library-functions.jinja <- c-ode/library_functions.c.jinja".to_string(),
            "cuda-cooperative-factor.cu.jinja <- cuda-ode/cooperative_factor.cu.jinja".to_string(),
            "cuda-device-support.cu.jinja <- cuda-ode/device_support.cu.jinja".to_string(),
            "cuda-map-dispatch.json.jinja <- cuda-ode/map_dispatch.json.jinja".to_string(),
            "cuda-model-ode.cu.jinja <- cuda-ode/model_ode.cu.jinja".to_string(),
            "fmi-c-kernel.jinja <- fmi3/scalar_kernel.jinja".to_string(),
            "fmi-dae-mode.jinja <- fmi3/dae_mode.jinja".to_string(),
            "fmi-loop-program.c.jinja <- fmi3/loop_program.c.jinja".to_string(),
            "fmi-ls-wasm-manifest.xml.jinja <- fmi-ls-wasm/manifest.xml.jinja".to_string(),
            "fmi-matrix-product.jinja <- fmi3/matrix_product.jinja".to_string(),
            "fmi-me-projection.jinja <- fmi3/me_projection.jinja".to_string(),
            "fmi-ordered-arithmetic.c.jinja <- fmi3/ordered_arithmetic.c.jinja".to_string(),
            "fmi-owner-definition.c.jinja <- fmi3/owner_definition.c.jinja".to_string(),
            "fmi-packed-symmetric-product.c.jinja <- fmi3/packed_symmetric_product.c.jinja"
                .to_string(),
            "fmi-panel-cholesky.c.jinja <- fmi3/panel_cholesky.c.jinja".to_string(),
            "fmi-rank-update.c.jinja <- fmi3/rank_update.c.jinja".to_string(),
            "fmi-scalar-events.jinja <- fmi3/scalar_events.jinja".to_string(),
            "fmi-state-serialization.jinja <- fmi3/state_serialization.jinja".to_string(),
            "fmi-step-math.jinja <- fmi3/step_math.jinja".to_string(),
            "fmi-total-tangent.jinja <- fmi3/total_tangent.jinja".to_string(),
            "fmi-typed-arithmetic.jinja <- fmi3/typed_arithmetic.jinja".to_string(),
            "fmi-typed-functions.jinja <- fmi3/typed_functions.jinja".to_string(),
            "fmi-typed-tensors.jinja <- fmi3/typed_tensors.jinja".to_string(),
            "fmi-unilateral-prefix.c.jinja <- fmi3/unilateral_prefix.c.jinja".to_string(),
            "fmi3-model.c.jinja <- fmi3/model.c.jinja".to_string(),
            "fmi3-model.h.jinja <- fmi3/model.h.jinja".to_string(),
            "fmi3-modelDescription.xml.jinja <- fmi3/modelDescription.xml.jinja".to_string(),
            "fmi3-rmc_assign.c.jinja <- fmi3/rmc_assign.c.jinja".to_string(),
            "fmi3-rmc_functions.c.jinja <- fmi3/rmc_functions.c.jinja".to_string(),
            "fmi3-rmc_isolators.c.jinja <- fmi3/rmc_isolators.c.jinja".to_string(),
            "fmi3-rmc_jacobian.c.jinja <- fmi3/rmc_jacobian.c.jinja".to_string(),
            "fmi3-rmc_rows.c.jinja <- fmi3/rmc_rows.c.jinja".to_string(),
            "fmi3-terminalsAndIcons.xml.jinja <- fmi3/terminalsAndIcons.xml.jinja".to_string(),
            "galec-c-symbols.jinja <- embedded-c-galec/symbols.jinja".to_string(),
            "galec-clang-format.jinja <- embedded-c-galec/clang_format.jinja".to_string(),
            "galec-kernels.c.jinja <- embedded-c-galec/kernels.c.jinja".to_string(),
            "galec-kernels.h.jinja <- embedded-c-galec/kernels.h.jinja".to_string(),
            "galec-model.c.jinja <- embedded-c-galec/model.c.jinja".to_string(),
            "galec-model.h.jinja <- embedded-c-galec/model.h.jinja".to_string(),
            "galec-solve-c.jinja <- embedded-c-galec/solve_c.jinja".to_string(),
            "modelica-flat-functions.jinja <- base-modelica/functions.jinja".to_string(),
            "rust-fixed-ode-bracket.jinja <- rust-fixed-ode/bracket.rs".to_string(),
            "rust-fixed-ode-events.jinja <- rust-fixed-ode/events.rs".to_string(),
            "rust-fixed-ode-location-kernels.jinja <- rust-fixed-ode/location_kernels.rs"
                .to_string(),
            "rust-library-functions.jinja <- rust-ode/library_functions.rs.jinja".to_string(),
            "rust-typed-owners.jinja <- rust-ode/typed_owners.rs.jinja".to_string(),
            "wgsl-typed-functions.jinja <- wgsl-ode/typed_functions.jinja".to_string(),
        ],
        "the shared render-environment inventory changed"
    );
}

/// Base Modelica has no library to find a function in: the document declares
/// each function the model calls, under its full name as one identifier, before
/// the model (MCP-0031, grammar.md, start rule). A function body is statements:
/// `:=` assigns (MLS §11.2.1) and `end if` closes an if statement (MLS §11.2.6).
/// A component of a function that is neither input nor output is declared like
/// the others: Base Modelica has no `protected` section (grammar.md, B22).
#[test]
fn base_modelica_declares_the_functions_the_model_calls() {
    let fixture = compile_fixture(FUNCTIONS_MODEL, FUNCTIONS_SOURCE);
    let files = render_target_files(&fixture.compiled, fixture.model_name, "base-modelica", None)
        .unwrap_or_else(|error| panic!("base-modelica must render: {error:#}"));
    let text = &files[0].content;
    for expected in [
        "function 'Lib.scale'\n  input Real x;\n  output Real y;\n  Real k = 2;\nalgorithm\n  y := (k * x);\nend 'Lib.scale';",
        "function 'Lib.total'\n  input Real v[3];\n  output Real s;\nalgorithm\n  s := 0;\n  for i in 1:3 loop\n",
        "if (v[i] > 0) then\n          s := (s + v[i]);\n      end if;\n  end for;\nend 'Lib.total';",
        "der(x) = (-'Lib.scale'(x));",
        "z = 'Lib.total'({x, (2 * x), 3});",
    ] {
        assert!(
            text.contains(expected),
            "base-modelica must print `{expected}`:\n{text}"
        );
    }
    let functions = text.find("function 'Lib.total'").expect("function");
    let model = text.find("model 'Functions'").expect("model");
    assert!(
        functions < model,
        "base-modelica must declare the functions before the model:\n{text}"
    );
}

/// Flat Modelica is Modelica: a function component that is neither input nor
/// output is declared under `protected` (MLS §12.2). The two Modelica-source
/// targets share the function template and differ only in that section.
#[test]
fn flat_modelica_declares_a_function_local_under_protected() {
    let fixture = compile_fixture(FUNCTIONS_MODEL, FUNCTIONS_SOURCE);
    let files = render_target_files(&fixture.compiled, fixture.model_name, "flat-modelica", None)
        .unwrap_or_else(|error| panic!("flat-modelica must render: {error:#}"));
    let text = &files[0].content;
    let local = text.find("Real k = 2;").expect("the local of Lib.scale");
    let section = text[..local]
        .rfind("protected")
        .expect("a protected section");
    let output = text[..local].rfind("output Real y;").expect("the output");
    assert!(
        output < section && text[section..local].trim() == "protected",
        "flat-modelica must declare the local directly under `protected`:\n{text}"
    );
}
