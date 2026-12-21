use sha1::{Digest, Sha1};
use std::path::PathBuf;

fn fixture_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("fixtures")
        .join("fmi-ls-dae-upstream")
}

#[test]
fn fmi_ls_dae_contract_pins_exact_upstream_schema_bytes_and_registers_the_target() {
    let root = fixture_root();
    let expected = [
        (
            "schemas/fmi3LayeredStandardDaeManifest.xsd",
            "71131c7404e66a76b8962b52d3fa0a266f9666ab",
        ),
        (
            "schemas/LICENSE.txt",
            "b296dee6f153d4f425e16b47e1785460ac05fc88",
        ),
    ];
    for (relative, digest) in expected {
        let bytes = std::fs::read(root.join(relative)).expect("pinned fixture must be readable");
        assert_eq!(format!("{:x}", Sha1::digest(bytes)), digest, "{relative}");
    }

    let upstream = std::fs::read_to_string(root.join("UPSTREAM.md"))
        .expect("fixture provenance must be readable");
    assert!(upstream.contains("9505686a75b5b896e45285d5363554641136493e"));
    assert!(
        rumoca_compile::codegen::templates::builtin_target("fmi-ls-dae").is_some(),
        "the layered DAE profile is a built-in target"
    );
}

/// Render `model` of `source` with the fmi-ls-dae target; the unpacked FMU.
pub(super) fn render(source: &str, model: &str) -> (tempfile::TempDir, PathBuf) {
    let work = tempfile::tempdir().expect("fmi-ls-dae work directory");
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("compile {model}: {error:#}"));
    let out = work.path().join("fmi-ls-dae");
    rumoca::compile_packaged_target(&compiled, model, "fmi-ls-dae", out.clone())
        .unwrap_or_else(|error| panic!("render {model}: {error:#}"));
    (work, out.join(model))
}

fn manifest(fmu: &std::path::Path) -> String {
    std::fs::read_to_string(fmu.join("extra/org.fmi-standard.fmi-ls-dae/fmi-ls-manifest.xml"))
        .expect("the DAE manifest is rendered")
}

fn count(text: &str, element: &str) -> usize {
    text.matches(&format!("<{element} ")).count()
}

/// The example of fmi-ls-dae #72: one state, one algebraic variable, one
/// residual and one initial equation. The initial residuals are the residual
/// and the initial equation; the initial unknowns are the state, whose start
/// is a guess, and the algebraic variable.
#[test]
fn fmi_ls_dae_manifest_lists_the_dae_mode_and_its_initialization() {
    let (_work, fmu) = render(
        r#"
model InitialResidualExample
  Real x(start = 1);
  Real z;
initial equation
  0 = sin(x*z) + cos(z) + 1;
equation
  der(x) = x + z;
  0 = z^2 + z - 1 - x;
end InitialResidualExample;
"#,
        "InitialResidualExample",
    );
    let manifest = manifest(&fmu);
    assert!(manifest.contains(r#"providesDAEInitialization="true""#));
    for (element, expected) in [
        ("EnableDAEParameter", 1),
        ("AlgebraicVariable", 1),
        ("InitialAlgebraicVariable", 2),
        ("ContinuousStateDerivative", 1),
        ("Residual", 1),
        ("InitialResidual", 2),
    ] {
        assert_eq!(count(&manifest, element), expected, "{element}\n{manifest}");
    }
}

/// A binding between empty arrays (a lateral inflow of which a channel has
/// none) is no residual, and an empty array no algebraic variable: only `z`
/// and its equation remain.
#[test]
fn fmi_ls_dae_an_empty_array_equation_is_no_residual() {
    let (_work, fmu) = render(
        r#"
model EmptyEquation
  model Port
    Real Q;
  end Port;
  parameter Integer n = 0;
  Port lateral[n];
  Real inflow[n] = lateral.Q;
  Real x(start = 1, fixed = true);
  Real z;
equation
  z = 3 * x + sum(inflow);
  der(x) = -z;
end EmptyEquation;
"#,
        "EmptyEquation",
    );
    let manifest = manifest(&fmu);
    assert_eq!(count(&manifest, "AlgebraicVariable"), 1, "{manifest}");
    assert_eq!(count(&manifest, "Residual"), 1, "{manifest}");
}

/// `max` occurs only in an attribute program of the DAE mode; the C source
/// still defines the helper that program calls.
#[test]
fn fmi_ls_dae_defines_the_extremum_helper_its_programs_call() {
    let (_work, fmu) = render(
        r#"
model AttributeExtremum
  parameter Real a = 1;
  parameter Real b = 2;
  Real h(start = 3, fixed = true, min = max(a, b));
equation
  der(h) = -h;
end AttributeExtremum;
"#,
        "AttributeExtremum",
    );
    let sources = ["model.c", "model.h"]
        .map(|file| std::fs::read_to_string(fmu.join("sources").join(file)).expect(file))
        .concat();
    assert!(
        sources.contains("rumoca_real_max(r["),
        "an attribute program calls the helper"
    );
    assert!(
        sources.contains("double rumoca_real_max(double"),
        "the helper is defined"
    );
}

/// The initial equation determines one element of `x`; FMI marks the whole
/// array approx. The initial system is square on the scalars the
/// initialization solves for: `x[1]` and `z` for two initial residuals.
#[test]
fn fmi_ls_dae_initial_system_is_square_on_the_projected_scalars() {
    let (_work, fmu) = render(
        r#"
model PartialInit
  Real x[2](each start = 1);
  Real z;
equation
  der(x) = -x .+ z;
  z = x[1] + x[2];
initial equation
  x[1] = 3;
end PartialInit;
"#,
        "PartialInit",
    );
    let manifest = manifest(&fmu);
    assert_eq!(
        count(&manifest, "InitialAlgebraicVariable"),
        2,
        "{manifest}"
    );
    assert_eq!(count(&manifest, "InitialResidual"), 2, "{manifest}");
}

fn model_description(fmu: &std::path::Path) -> String {
    std::fs::read_to_string(fmu.join("modelDescription.xml")).expect("the model description")
}

/// The causality of the model variable `name`, if the FMU has it.
fn causality<'a>(model_description: &'a str, name: &str) -> Option<&'a str> {
    let variable = model_description
        .lines()
        .find(|line| line.contains(&format!(r#" name="{name}""#)))?;
    let (_, rest) = variable.split_once(r#"causality=""#)?;
    rest.split('"').next()
}

/// `H = Hset` fixes a level by an input while the balance reads `der(A(H))`:
/// index reduction needs `der(Hset)`, which the FMU takes as an input, as
/// OpenModelica's `--fmiInputDerivatives` does. `q` is not differentiated, so
/// it gets no derivative input. No state is left: `H`, `A` and `Qout` are
/// algebraic, with a residual each.
#[test]
fn fmi_ls_dae_reads_the_derivative_of_a_differentiated_input_as_an_input() {
    let (_work, fmu) = render(
        r#"
model InputDerivative
  Real H(start = 1);
  Real A;
  Real Qout;
  input Real q = 1;
  input Real Hset = 2;
equation
  A = (0.5 * H + 3) * H;
  der(A) = q - Qout;
  H = Hset;
end InputDerivative;
"#,
        "InputDerivative",
    );
    let description = model_description(&fmu);
    assert_eq!(causality(&description, "Hset"), Some("input"));
    assert_eq!(causality(&description, "der(Hset)"), Some("input"));
    assert_eq!(causality(&description, "der(q)"), None, "{description}");
    let manifest = manifest(&fmu);
    for (element, expected) in [
        ("AlgebraicVariable", 3),
        ("Residual", 3),
        ("ContinuousStateDerivative", 0),
    ] {
        assert_eq!(count(&manifest, element), expected, "{element}\n{manifest}");
    }
}

/// An array input differentiates to an array input of the same shape.
#[test]
fn fmi_ls_dae_derivative_input_of_an_array_input_has_its_shape() {
    let (_work, fmu) = render(
        r#"
model ArrayInputDerivative
  Real H[2](each start = 1);
  Real A[2];
  Real Qout[2];
  input Real Hset[2] = {2, 3};
equation
  A = 3 * H;
  der(A) = -Qout;
  H = Hset;
end ArrayInputDerivative;
"#,
        "ArrayInputDerivative",
    );
    let description = model_description(&fmu);
    assert_eq!(causality(&description, "der(Hset)"), Some("input"));
    let after = description
        .split_once(r#" name="der(Hset)""#)
        .expect("the derivative input")
        .1;
    let variable = after.split_once("</Float64>").map_or(after, |(v, _)| v);
    assert!(variable.contains(r#"<Dimension start="2"/>"#), "{variable}");
}

/// A forcing of which the model has none: `transpose(M) * q` over zero rows
/// contributes zero, and the export has one residual, for `d`.
#[test]
fn fmi_ls_dae_exports_a_product_over_an_empty_extent() {
    let (_work, fmu) = render(
        r#"
model ZeroSizeProduct
  parameter Integer n = 0;
  parameter Real M[n, 2] = fill(1.0, n, 2);
  input Real q[n];
  Real x[2](each start = 1, each fixed = true);
  Real d[2];
equation
  d = transpose(M) * q;
  der(x) = -x + d;
end ZeroSizeProduct;
"#,
        "ZeroSizeProduct",
    );
    let manifest = manifest(&fmu);
    assert_eq!(count(&manifest, "AlgebraicVariable"), 1, "{manifest}");
    assert_eq!(count(&manifest, "Residual"), 1, "{manifest}");
    assert_eq!(
        count(&manifest, "ContinuousStateDerivative"),
        1,
        "{manifest}"
    );
}

/// The rendered manifest is valid against the pinned schema of fmi-ls-dae
/// #72. The schema's two FMI imports resolve through the fixture's catalog
/// to the vendored FMI 3.0.2 schemas, without the network.
#[test]
fn fmi_ls_dae_manifest_is_valid_against_the_pinned_schema() {
    if !xmllint_is_available("fmi-ls-dae schema validation") {
        return;
    }
    for (source, model) in [
        (
            r#"
model InitialResidualExample
  Real x(start = 1);
  Real z;
initial equation
  0 = sin(x*z) + cos(z) + 1;
equation
  der(x) = x + z;
  0 = z^2 + z - 1 - x;
end InitialResidualExample;
"#,
            "InitialResidualExample",
        ),
        (
            r#"
model ArrayResiduals
  parameter Real b = 2;
  Real x[2](each start = 1, each fixed = true);
  Real z[2](each min = b);
  input Real u = 0;
equation
  der(x) = -x + z;
  z = 3 * x .+ u;
end ArrayResiduals;
"#,
            "ArrayResiduals",
        ),
    ] {
        let (_work, fmu) = render(source, model);
        let manifest = fmu.join("extra/org.fmi-standard.fmi-ls-dae/fmi-ls-manifest.xml");
        let output = validate(&manifest);
        assert!(
            output.status.success(),
            "{model}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        // The model description, with the residual variables and the
        // attribute annotations, is valid FMI 3.0.2.
        let official = std::process::Command::new("xmllint")
            .args(["--noout", "--nonet", "--schema"])
            .arg(fixture_root().join("../fmi-ls-wasm-schema/fmi3ModelDescription.xsd"))
            .arg(fmu.join("modelDescription.xml"))
            .output()
            .expect("run xmllint");
        assert!(
            official.status.success(),
            "{model}: {}",
            String::from_utf8_lossy(&official.stderr)
        );
        // Every value reference names one variable: the residuals and the
        // switch are disjoint from the model's own variables.
        let description = model_description(&fmu);
        let mut references = description
            .split(r#" valueReference=""#)
            .skip(1)
            .filter(|rest| rest.contains("causality="))
            .map(|rest| rest.split('"').next().unwrap().to_string())
            .collect::<Vec<_>>();
        let count = references.len();
        references.sort();
        references.dedup();
        assert_eq!(references.len(), count, "{model}: {description}");
    }
}

/// Validate a manifest against the pinned schema, without the network.
fn validate(manifest: &std::path::Path) -> std::process::Output {
    let schemas = fixture_root().join("schemas");
    std::process::Command::new("xmllint")
        .env("XML_CATALOG_FILES", schemas.join("catalog.xml"))
        .args(["--noout", "--nonet", "--schema"])
        .arg(schemas.join("fmi3LayeredStandardDaeManifest.xsd"))
        .arg(manifest)
        .output()
        .expect("run xmllint")
}

/// Ablated manifests are invalid: one without the switch, one without its
/// algebraic variables, one whose residual has no value reference, and one
/// with the root element of an earlier draft.
#[test]
fn fmi_ls_dae_ablated_manifests_are_invalid() {
    if !xmllint_is_available("fmi-ls-dae ablated-manifest check") {
        return;
    }
    let (work, fmu) = render(
        r#"
model InitialResidualExample
  Real x(start = 1);
  Real z;
initial equation
  0 = sin(x*z) + cos(z) + 1;
equation
  der(x) = x + z;
  0 = z^2 + z - 1 - x;
end InitialResidualExample;
"#,
        "InitialResidualExample",
    );
    let manifest = manifest(&fmu);
    let line = |start: &str| {
        let line = manifest
            .lines()
            .find(|line| line.trim_start().starts_with(start))
            .unwrap_or_else(|| panic!("no {start} in {manifest}"));
        format!("{line}\n")
    };
    let algebraic = manifest
        .split_once("  <AlgebraicVariables>")
        .and_then(|(_, rest)| rest.split_once("</AlgebraicVariables>\n"))
        .map(|(body, _)| format!("  <AlgebraicVariables>{body}</AlgebraicVariables>\n"))
        .expect("the algebraic variables");
    let residual = line("<Residual ");
    let ablations = [
        (
            "no switch",
            manifest.replace(&line("<EnableDAEParameter "), ""),
        ),
        ("no algebraic variables", manifest.replace(&algebraic, "")),
        (
            "a residual without a value reference",
            manifest.replace(&residual, "    <Residual/>\n"),
        ),
        (
            "the root element of an earlier draft",
            manifest.replace("fmiDAEManifest", "fmi-ls-dae"),
        ),
    ];
    for (what, ablated) in ablations {
        assert_ne!(ablated, manifest, "{what}: the ablation applies");
        let path = work.path().join("ablated.xml");
        std::fs::write(&path, ablated).unwrap();
        assert!(!validate(&path).status.success(), "{what} is valid");
    }
}

/// The FMU packages the pinned schema and its licence, byte for byte, beside
/// the manifest.
#[test]
fn fmi_ls_dae_packages_the_pinned_schema() {
    let (_work, fmu) = render(
        "model Packaged Real x(start = 1, fixed = true); Real z; \
         equation der(x) = -z; z = 2 * x; end Packaged;",
        "Packaged",
    );
    let packaged = fmu.join("extra/org.fmi-standard.fmi-ls-dae/schema");
    for file in ["fmi3LayeredStandardDaeManifest.xsd", "LICENSE.txt"] {
        assert_eq!(
            std::fs::read(packaged.join(file)).expect(file),
            std::fs::read(fixture_root().join("schemas").join(file)).expect(file),
            "{file}"
        );
    }
}

/// A missing `xmllint` skips the check locally and fails the strict CI lane,
/// as every template-runtime check that needs an external program does.
fn xmllint_is_available(check: &str) -> bool {
    let available = std::process::Command::new("xmllint")
        .arg("--version")
        .output()
        .is_ok();
    super::template_runtime_policy::prerequisites_are_available(check, &[("xmllint", available)])
}
