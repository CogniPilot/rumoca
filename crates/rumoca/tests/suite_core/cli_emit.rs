//! End-to-end coverage for `rumoca compile --emit <stage>` (and `--inspect`).
//!
//! These invoke the real binary so the codegen templates and IR serialization
//! are exercised, including the AST JSON map-key representation.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::tempdir;

/// A small model that uses a `parameter`, a `when` equation, and `der()` — the
/// features whose rendering/serialization previously broke the AST emitters.
const FIXTURE: &str = "\
model EmitFixture
  parameter Real g = 9.81;
  Real x(start = 1);
  Real v(start = 0);
equation
  der(x) = v;
  der(v) = -g;
  when x < 0 then
    reinit(v, -v);
  end when;
end EmitFixture;
";

/// The `when` in `FIXTURE` is refused by the Modelica dumps, whose template
/// cannot print events yet (pinned in `flat_mo_dump_gate`), so the Modelica
/// stages render this event-free model.
const MODELICA_STAGES_FIXTURE: &str = "\
model ModelicaStagesFixture
  parameter Real g = 9.81;
  Real x(start = 1);
  Real v(start = 0);
equation
  der(x) = v;
  der(v) = -g;
end ModelicaStagesFixture;
";

const FLAT_ONLY_FIXTURE: &str = "\
model FlatOnlyFixture
  Real x;
algorithm
  x := 1;
end FlatOnlyFixture;
";

const STRUCTURED_EQUATION_FIXTURE: &str = "\
model StructuredEquationFixture
  parameter Integer N = 3;
  Real x[N];
equation
  for i in 1:N loop
    x[i] = i;
  end for;
end StructuredEquationFixture;
";

const NON_MATERIALIZED_STRUCTURED_FIXTURE: &str = "\
model NonMaterializedStructuredFixture
  parameter Integer N = 6;
  parameter Real k = 1;
  Real x[N](each start = 1);
equation
  for i in 1:N loop
    der(x[i]) = -k * x[i] + 0.5;
  end for;
end NonMaterializedStructuredFixture;
";

const OCCURRENCE_SCOPED_VARIABILITY_FIXTURE: &str = "\
model ParameterFamily
  parameter Integer N = 6;
  parameter Real p = 2;
  Real h[N];
equation
  for i in 1:N loop
    h[i] = p * i;
  end for;
end ParameterFamily;

model StateFamily
  parameter Integer N = 6;
  Real h[N];
  Real x[N](each start = 1);
equation
  for i in 1:N loop
    h[i] = x[i];
  end for;
  for i in 1:N loop
    der(x[i]) = -h[i];
  end for;
end StateFamily;

model OccurrenceScopedVariabilityFixture
  ParameterFamily parameterFamily;
  StateFamily stateFamily;
end OccurrenceScopedVariabilityFixture;
";

/// A model whose base class lives in a library that the `--source-root` the
/// test passes does not provide (issue #432: the MSL `Modelica` package
/// without the top-level `Complex` package beside it).
const UNRESOLVABLE_BASE_FIXTURE: &str = "\
model UnresolvableBaseFixture
  extends MissingLibrary.Base;
  Real x(start = 1);
equation
  der(x) = -x;
end UnresolvableBaseFixture;
";

/// A file with no model, block, or class to select.
const PACKAGE_ONLY_FIXTURE: &str = "\
package HelpersOnly
  function twice
    input Real u;
    output Real y;
  algorithm
    y := 2 * u;
  end twice;
end HelpersOnly;
";

fn fixture_file() -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = tempdir().expect("tempdir");
    let file = dir.path().join("EmitFixture.mo");
    fs::write(&file, FIXTURE).expect("write fixture");
    (dir, file)
}

fn named_fixture_file(name: &str, source: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = tempdir().expect("tempdir");
    let file = dir.path().join(format!("{name}.mo"));
    fs::write(&file, source).expect("write fixture");
    (dir, file)
}

fn compile_emit(file: &Path, emit: &str) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(file)
        .arg("--emit")
        .arg(emit)
        .output()
        .unwrap_or_else(|err| panic!("run rumoca compile --emit {emit}: {err}"))
}

fn compile_emit_to(file: &Path, emit: &str, output: &Path) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(file)
        .arg("--model")
        .arg("EmitFixture")
        .arg("--emit")
        .arg(emit)
        .arg("--output")
        .arg(output)
        .output()
        .unwrap_or_else(|err| panic!("run rumoca compile --emit {emit}: {err}"))
}

/// Run `compile --emit` with one `--source-root`, keeping the source-root
/// cache beside the fixture so the run never touches the platform cache.
fn compile_emit_with_source_root(file: &Path, root: &Path, emit: &str) -> std::process::Output {
    let cache_dir = root.join(".rumoca-cache");
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(file)
        .arg("--source-root")
        .arg(root)
        .arg("--emit")
        .arg(emit)
        .arg("--cache-dir")
        .arg(&cache_dir)
        .output()
        .unwrap_or_else(|err| panic!("run rumoca compile --emit {emit}: {err}"))
}

/// Write a source root holding one empty `MissingLibrary` package and return
/// the directory that `--source-root` should name.
fn missing_library_source_root(dir: &Path) -> std::path::PathBuf {
    let root = dir.join("libraries");
    let package = root.join("MissingLibrary");
    fs::create_dir_all(&package).expect("create source root");
    fs::write(
        package.join("package.mo"),
        "package MissingLibrary\nend MissingLibrary;\n",
    )
    .expect("write package.mo");
    root
}

fn assert_emit_ok(file: &Path, emit: &str) -> String {
    let output = compile_emit(file, emit);
    let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "`compile --emit {emit}` failed (status {:?}).\nstdout:\n{stdout}\nstderr:\n{stderr}",
        output.status.code()
    );
    assert!(
        !stdout.trim().is_empty(),
        "`compile --emit {emit}` produced empty output"
    );
    stdout
}

#[test]
fn default_compile_reports_model_counts_balance_and_next_commands() {
    let (_dir, file) = fixture_file();
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(&file)
        .output()
        .expect("run default compile summary");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    for expected in [
        "Compilation successful!",
        "Model: EmitFixture",
        "States: 2",
        "Parameters: 1",
        "Balance: 0 (equations - unknowns)",
        "Status: BALANCED",
        "Use `rumoca compile <file> --emit dae-mo`",
        "Use `rumoca compile <file> --target <TARGET>`",
        "Use `rumoca sim <file> --inspect structure`",
    ] {
        assert!(
            stdout.contains(expected),
            "missing `{expected}` in:\n{stdout}"
        );
    }
}

#[test]
fn emit_modelica_stages_render() {
    let (_dir, file) = named_fixture_file("ModelicaStagesFixture", MODELICA_STAGES_FIXTURE);
    // Each Modelica-form stage renders the model's equations.
    for emit in ["flat-mo", "dae-mo"] {
        let out = assert_emit_ok(&file, emit);
        assert!(
            out.contains("der(x)"),
            "`--emit {emit}` should render the model equations, got:\n{out}"
        );
    }
}

#[test]
fn emit_json_stages_are_valid_json() {
    let (_dir, file) = fixture_file();
    for emit in ["ast-json", "flat-json", "dae-json", "solve-json"] {
        let out = assert_emit_ok(&file, emit);
        serde_json::from_str::<serde_json::Value>(&out)
            .unwrap_or_else(|err| panic!("`--emit {emit}` did not produce valid JSON: {err}"));
    }
}

#[test]
fn emit_ast_json_needs_no_name_resolution() {
    let (dir, file) = named_fixture_file("UnresolvableBaseFixture", UNRESOLVABLE_BASE_FIXTURE);
    let root = missing_library_source_root(dir.path());

    let ast = compile_emit_with_source_root(&file, &root, "ast-json");
    let stdout = String::from_utf8_lossy(&ast.stdout);
    assert!(
        ast.status.success(),
        "`--emit ast-json` must not need name resolution.\nstderr:\n{}",
        String::from_utf8_lossy(&ast.stderr)
    );
    let json = serde_json::from_str::<serde_json::Value>(&stdout)
        .expect("`--emit ast-json` should produce valid JSON");
    let class = &json["classes"]["UnresolvableBaseFixture"];
    assert!(
        class.is_object(),
        "the dump should be the parser's tree of the input file, got:\n{stdout}"
    );
    assert!(
        stdout.contains("MissingLibrary"),
        "the unresolved extends clause should survive in the syntax tree"
    );

    let flat = compile_emit_with_source_root(&file, &root, "flat-json");
    let stderr = String::from_utf8_lossy(&flat.stderr);
    assert!(
        !flat.status.success(),
        "`--emit flat-json` still resolves the model closure and must fail"
    );
    assert!(
        stderr.contains("MissingLibrary"),
        "the flat stage should name the missing base class, got:\n{stderr}"
    );
}

#[test]
fn emit_ast_json_dumps_a_file_without_a_model() {
    let (_dir, file) = named_fixture_file("HelpersOnly", PACKAGE_ONLY_FIXTURE);
    let out = assert_emit_ok(&file, "ast-json");
    let json = serde_json::from_str::<serde_json::Value>(&out)
        .expect("`--emit ast-json` should produce valid JSON");
    assert!(
        json["classes"]["HelpersOnly"].is_object(),
        "the AST dump selects no model, so a package-only file dumps, got:\n{out}"
    );
}

#[test]
fn emit_ast_json_reports_syntax_errors() {
    let (_dir, file) = named_fixture_file("Broken", "model Broken\n  Real x\nend Broken;\n");
    let out = compile_emit(&file, "ast-json");
    assert!(
        !out.status.success(),
        "a file that does not parse has no syntax tree to dump"
    );
    assert!(
        out.stdout.is_empty(),
        "a failed dump must not write a partial tree to stdout"
    );
}

#[test]
fn failed_emit_invalidates_previous_output() {
    let (dir, file) = fixture_file();
    let artifact = dir.path().join("artifact.json");
    let first = compile_emit_to(&file, "dae-json", &artifact);
    assert!(first.status.success(), "initial emit must succeed");
    assert!(artifact.is_file(), "initial emit must create its artifact");

    fs::write(&file, FIXTURE.replace("-g", "-missingSymbol")).expect("break fixture");
    let second = compile_emit_to(&file, "dae-json", &artifact);
    assert!(
        !second.status.success(),
        "broken source must fail compilation"
    );
    assert!(
        !artifact.exists(),
        "failed compilation must not leave the previous IR artifact"
    );
}

fn compile_owned_output(
    cwd: &Path,
    source: &Path,
    options: &[&str],
    output: &Path,
    cache: &Path,
) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .current_dir(cwd)
        .arg("compile")
        .arg(source)
        .args(options)
        .arg("--output")
        .arg(output)
        .arg("--cache-dir")
        .arg(cache)
        .output()
        .expect("run file-backed compile")
}

#[test]
fn parse_failure_invalidates_owned_outputs_without_model_inference() {
    for (options, destination, product) in [
        (
            &["--emit-standard-modelica"][..],
            "output/expanded.mo",
            "output/expanded.mo",
        ),
        (
            &["--target", "flat-modelica"][..],
            "output",
            "output/ModelicaStagesFixture_flat.mo",
        ),
    ] {
        let dir = tempdir().expect("tempdir");
        let input = dir.path().join("input");
        fs::create_dir(&input).expect("create isolated source root");
        fs::create_dir(dir.path().join("output")).expect("create output directory");
        let source = input.join("ModelicaStagesFixture.mo");
        let destination = dir.path().join(destination);
        let product = dir.path().join(product);
        let neighbor = dir.path().join("output/notes.txt");
        fs::write(&source, MODELICA_STAGES_FIXTURE).expect("write good source");
        fs::write(&neighbor, "user notes").expect("write unrelated neighbor");

        let first = compile_owned_output(
            product.parent().unwrap(),
            &source,
            options,
            &destination,
            &dir.path().join("cache-ok"),
        );
        assert!(
            first.status.success(),
            "{}",
            String::from_utf8_lossy(&first.stderr)
        );
        assert!(product.is_file(), "{}", product.display());
        let second = compile_owned_output(
            dir.path(),
            &source,
            options,
            &destination,
            &dir.path().join("cache-repeat"),
        );
        assert!(
            second.status.success(),
            "{}",
            String::from_utf8_lossy(&second.stderr)
        );
        assert!(product.is_file(), "{}", product.display());

        fs::write(&source, "model ;\n").expect("break source before model selection");
        let failed = compile_owned_output(
            dir.path(),
            &source,
            options,
            &destination,
            &dir.path().join("cache-fail"),
        );
        assert!(!failed.status.success());
        assert!(String::from_utf8_lossy(&failed.stderr).contains("EP001"));
        assert!(!product.exists(), "stale product: {}", product.display());
        assert_eq!(fs::read_to_string(neighbor).unwrap(), "user notes");
    }
}

#[cfg(all(unix, feature = "fmu-packaging"))]
#[test]
fn cli_publishes_and_rebuilds_a_package_inside_a_read_only_parent() {
    use std::os::unix::fs::PermissionsExt;

    let (dir, source) = named_fixture_file("ModelicaStagesFixture", MODELICA_STAGES_FIXTURE);
    let parent = dir.path().join("caller");
    let destination = parent.join("output");
    fs::create_dir_all(&destination).expect("create the caller's output directory");
    let compile = || {
        compile_owned_output(
            dir.path(),
            &source,
            &["--target", "fmi3"],
            &destination,
            &dir.path().join("cache"),
        )
    };

    fs::set_permissions(&parent, fs::Permissions::from_mode(0o555)).unwrap();
    let first = compile();
    let second = compile();
    fs::set_permissions(&parent, fs::Permissions::from_mode(0o755)).unwrap();

    for publication in [first, second] {
        assert!(
            publication.status.success(),
            "{}",
            String::from_utf8_lossy(&publication.stderr),
        );
    }
    assert!(destination.join("ModelicaStagesFixture.fmu").is_file());
    assert!(destination.join(".rumoca-products").is_dir());
    assert!(!parent.join(".rumoca-products").exists());
}

#[test]
fn failed_emit_preserves_an_unowned_destination() {
    let (dir, source) = named_fixture_file("Broken", "model ;\n");
    let output = dir.path().join("notes.txt");
    fs::write(&output, "user notes").expect("write unrelated destination");
    let failed = compile_owned_output(
        dir.path(),
        &source,
        &["--emit", "dae-json"],
        &output,
        &dir.path().join("cache"),
    );
    assert!(!failed.status.success());
    assert_eq!(fs::read_to_string(output).unwrap(), "user notes");
}

#[test]
fn missing_or_malformed_inventory_preserves_an_existing_product() {
    for corrupt in [false, true] {
        let (dir, source) = named_fixture_file("ModelicaStagesFixture", MODELICA_STAGES_FIXTURE);
        let output = dir.path().join("dae.json");
        let cache = dir.path().join("cache");
        let options = ["--emit", "dae-json"];
        let first = compile_owned_output(dir.path(), &source, &options, &output, &cache);
        assert!(
            first.status.success(),
            "{}",
            String::from_utf8_lossy(&first.stderr)
        );
        let expected = fs::read(&output).expect("read first product");
        let state_dir = dir.path().join(".rumoca-products");
        let receipt = fs::read_dir(state_dir)
            .expect("read inventory directory")
            .map(|entry| entry.expect("read inventory entry").path())
            .find(|path| path.extension().is_some_and(|ext| ext == "json"))
            .expect("locate inventory");
        if corrupt {
            fs::write(receipt, b"[{").expect("damage inventory");
        } else {
            fs::remove_file(receipt).expect("remove inventory");
        }
        fs::write(&source, "model ;\n").expect("break input");
        let failed = compile_owned_output(dir.path(), &source, &options, &output, &cache);
        assert!(!failed.status.success());
        assert_eq!(fs::read(&output).expect("read preserved product"), expected);
    }
}

#[test]
fn emit_flat_json_stops_before_todae() {
    let (_dir, file) = named_fixture_file("FlatOnlyFixture", FLAT_ONLY_FIXTURE);
    let out = assert_emit_ok(&file, "flat-json");
    let json = serde_json::from_str::<serde_json::Value>(&out)
        .expect("flat-json should produce valid JSON even when later phases reject the model");
    assert!(
        json.get("algorithms").is_some(),
        "flat artifact should contain the model algorithm section, got:\n{out}"
    );
}

#[test]
fn emit_flat_json_exposes_structured_equation_families() {
    let (_dir, file) = named_fixture_file("StructuredEquationFixture", STRUCTURED_EQUATION_FIXTURE);
    let out = assert_emit_ok(&file, "flat-json");
    let json = serde_json::from_str::<serde_json::Value>(&out)
        .expect("flat-json should produce valid JSON");
    let families = json
        .get("structured_equations")
        .and_then(serde_json::Value::as_array)
        .expect("flat artifact should expose structured_equations");

    assert_eq!(families.len(), 1);
    assert!(
        json.get("for_equations").is_none(),
        "flat artifact should not expose obsolete for_equations key, got:\n{out}"
    );
    assert_eq!(
        families[0]["domain"]["binders"][0]["display_name"],
        serde_json::json!("i")
    );
    assert_eq!(families[0]["equations_per_point"], serde_json::json!(1));
    assert!(
        families[0].get("iterations").is_none(),
        "structured family should not serialize one entry per scalar iteration"
    );
}

/// A non-materialized Flat family's interior rows are placeholders; the
/// Modelica export prints the family as the `for` loop its template states
/// instead of reading them.
#[test]
fn flat_modelica_prints_non_materialized_structured_families_as_loops() {
    let (_dir, file) = named_fixture_file(
        "NonMaterializedStructuredFixture",
        NON_MATERIALIZED_STRUCTURED_FIXTURE,
    );
    let output = compile_emit(&file, "flat-mo");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "the family renders as a loop:\n{stderr}"
    );
    assert!(
        stdout.contains("for i in 1:6 loop") && stdout.contains("end for;"),
        "the family is printed as its source loop:\n{stdout}"
    );
    assert!(
        !stdout.contains("= 0.0"),
        "Flat export must not publish cheapened placeholder bodies:\n{stdout}"
    );
}

const RELOADABLE_FLAT_FIXTURE: &str = "\
package Types
  type Mode = enumeration(Off, On);
end Types;
model ReloadableFlatFixture
  parameter Types.Mode mode = Types.Mode.On;
  parameter Real p0[3] = {1, 2, 3};
  parameter Real a[3] = {1, 1, 2};
  Real x[3](start = p0, each fixed = true, each stateSelect = StateSelect.prefer);
  parameter Integer n1 = 1;
  parameter Integer n2 = 2;
  Boolean differs;
equation
  der(x) = -(a .* x);
  differs = n1 <> n2;
end ReloadableFlatFixture;
";

/// The Flat Modelica export reloads: an enumeration type keeps its declaring
/// package, an elementwise product stays `.*` (not the scalar product `*`),
/// inequality is Modelica's `<>`, an array-valued start takes no `each`, and
/// `stateSelect` uses the predefined literal's spelling.
#[test]
fn flat_modelica_export_spells_reloadable_modelica() {
    let (_dir, file) = named_fixture_file("ReloadableFlatFixture", RELOADABLE_FLAT_FIXTURE);
    let out = assert_emit_ok(&file, "flat-mo");
    for expected in [
        "parameter Types.Mode mode",
        ".* x",
        "<>",
        "x(start = p0",
        "stateSelect = StateSelect.prefer",
    ] {
        assert!(out.contains(expected), "missing `{expected}` in:\n{out}");
    }
}

/// The Flat JSON dump is the self-describing sibling of the export above: it
/// serializes the cheapened rows AND the `interiors` owner that says
/// they are cheapened, so it makes no claim a checked view could falsify
/// and is deliberately not refused.
#[test]
fn flat_json_publishes_the_materialization_flag_with_the_cheapened_rows() {
    let (_dir, file) = named_fixture_file(
        "NonMaterializedStructuredFixture",
        NON_MATERIALIZED_STRUCTURED_FIXTURE,
    );
    let out = assert_emit_ok(&file, "flat-json");
    let json =
        serde_json::from_str::<serde_json::Value>(&out).expect("flat-json must be valid JSON");
    let families = json
        .get("structured_equations")
        .and_then(serde_json::Value::as_array)
        .expect("flat artifact exposes structured_equations");
    assert!(
        families
            .iter()
            .any(|family| family["interiors"] != serde_json::json!("Materialized")),
        "the dump must state that its interior rows are not materialized:\n{out}"
    );
}

#[test]
fn same_named_families_do_not_share_variability_proofs_across_occurrences() {
    let (_dir, file) = named_fixture_file(
        "OccurrenceScopedVariabilityFixture",
        OCCURRENCE_SCOPED_VARIABILITY_FIXTURE,
    );

    let out = assert_emit_ok(&file, "dae-json");
    serde_json::from_str::<serde_json::Value>(&out)
        .expect("occurrence-scoped family model should produce valid DAE JSON");
}

const DECLARED_CAUSALITY_FIXTURE: &str = "
model Vehicle
  output Real p(start = 0, fixed = true);
  output Real accel;
  output Boolean far;
equation
  accel = 1 - 0.1*p;
  der(p) = accel;
  far = p > 2;
end Vehicle;

model DeclaredCausalityFixture
  Vehicle vehicle;
  output Real y;
equation
  y = vehicle.accel;
end DeclaredCausalityFixture;
";

/// `role` is the runtime classification, so a nested declared `output` that is
/// a state or discrete is not `role == \"output\"`; its prefix is the separate
/// `declared_causality`, while `causality` is exported only at the top level.
#[test]
fn dae_json_keeps_the_declared_prefix_beside_role_and_causality() {
    let (_dir, file) = named_fixture_file("DeclaredCausalityFixture", DECLARED_CAUSALITY_FIXTURE);
    let out = assert_emit_ok(&file, "dae-json");
    let dae: serde_json::Value = serde_json::from_str(&out).expect("valid DAE JSON");
    let variables = dae["storage"]["variables"]
        .as_array()
        .expect("DAE variable catalog");
    let facts = |name: &str| {
        let variable = variables
            .iter()
            .find(|variable| variable["name"] == name)
            .unwrap_or_else(|| panic!("`{name}` is in the catalog: {out}"));
        let attributes = &variable["attributes"];
        (
            variable["role"].as_str().unwrap().to_owned(),
            attributes["causality"].as_str().unwrap().to_owned(),
            attributes["declared_causality"]
                .as_str()
                .unwrap()
                .to_owned(),
        )
    };
    let expected = |role: &str, causality: &str, declared: &str| {
        (role.to_owned(), causality.to_owned(), declared.to_owned())
    };
    assert_eq!(facts("vehicle.p"), expected("state", "local", "output"));
    assert_eq!(
        facts("vehicle.accel"),
        expected("output", "local", "output")
    );
    assert_eq!(
        facts("vehicle.far"),
        expected("discrete_value", "local", "output")
    );
    assert_eq!(facts("y"), expected("output", "output", "output"));
}

#[test]
fn inspect_structure_on_compile() {
    let (_dir, file) = fixture_file();
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(&file)
        .arg("--inspect")
        .arg("structure")
        .output()
        .expect("run rumoca compile --inspect structure");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "`compile --inspect structure` failed.\nstdout:\n{stdout}\nstderr:\n{stderr}"
    );
}

/// A description carrying control characters must re-parse after `--emit
/// dae-mo`.
///
/// The emitter used to render string literals with the `tojson` filter. JSON
/// spells BEL and VT as `\u0007` and `\u000b`, and Modelica has no `\u`
/// escape at all, so any emitted model whose description or unit carried one
/// was not readable by the parser that produced it. Modelica spells them
/// `\a` and `\v`, which is what `escape_modelica_string` already produced for
/// every other string rendering path.
#[test]
fn emitted_dae_modelica_escapes_control_characters_the_parser_accepts() {
    let source = concat!(
        "model Esc \"desc bell \\a vtab \\v tab \\t\"\n",
        "  Real x(unit = \"m\", start = 1.0) \"state bell \\a vtab \\v\";\n",
        "equation\n",
        "  der(x) = 0.0;\n",
        "end Esc;\n"
    );
    let (_dir, file) = named_fixture_file("Esc.mo", source);
    let emitted = assert_emit_ok(&file, "dae-mo");

    assert!(
        emitted.contains("\\a") && emitted.contains("\\v"),
        "emitted dae-mo lost the Modelica control-character escapes:\n{emitted}"
    );
    assert!(
        !emitted.contains("\\u0007") && !emitted.contains("\\u000b"),
        "emitted dae-mo used JSON escapes the Modelica grammar rejects:\n{emitted}"
    );

    // The round trip is the actual obligation: what we emit, we must read.
    let round_trip = tempdir().expect("tempdir");
    let reparsed = round_trip.path().join("Esc.mo");
    std::fs::write(&reparsed, &emitted).expect("write emitted model");
    let output = compile_emit(&reparsed, "dae-mo");
    assert!(
        output.status.success(),
        "emitted dae-mo did not re-parse (status {:?}).\nstderr:\n{}",
        output.status.code(),
        String::from_utf8_lossy(&output.stderr)
    );
}
