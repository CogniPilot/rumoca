//! Acceptance-surface coverage for `rumoca compile --target <dir>`.
//!
//! A code-gen target that consumes DAE-derived IR carries its whole
//! admissibility proof in the manifest's `[capabilities]` table: the
//! compact-family gate, the residual-algebraic gate, the Phase-DAE
//! temporal-operator invariant, and `SolveProblem::validate` itself all run
//! only through it. A manifest that omits the table therefore states nothing
//! about which models it can render, and rendering it anyway publishes bytes as
//! if they had been checked.
//!
//! Every refusal below is paired with a positive control that differs only by
//! the table, so neither can pass vacuously.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use tempfile::{TempDir, tempdir};

const FIXTURE: &str = "\
model AcceptanceFixture
  Real x(start = 1);
equation
  der(x) = -x;
end AcceptanceFixture;
";

#[test]
fn gpu_periodic_update_publishes_its_whole_parameter_range() {
    let dir = tempdir().expect("tempdir");
    let model = dir.path().join("ClockedVector.mo");
    fs::write(
        &model,
        r#"
model ClockedVector
  input Real command(start=0) = 0;
  output Real values[2](each start=0, each fixed=true);
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    values = {sample(command), 2.0 * sample(command)};
  end when;
end ClockedVector;
"#,
    )
    .expect("write clock fixture");
    for (target, extension, declaration, last_store, range_store) in [
        (
            "wgsl-ode",
            "wgsl",
            "var next: array<f32, 2>",
            "next[1u] = ",
            "sampled_p[1u + i] = next[0u + i]",
        ),
        (
            "cuda-ode",
            "cu",
            "double next[2]",
            "next[1] = ",
            "batch_p[1 + i] = next[0 + i]",
        ),
    ] {
        let generated = dir.path().join(target);
        let result = Command::new(env!("CARGO_BIN_EXE_rumoca"))
            .args(["compile", "--target", target])
            .arg(&model)
            .arg("--output")
            .arg(&generated)
            .output()
            .expect("render GPU artifact");
        assert!(
            result.status.success(),
            "{target}: {}",
            String::from_utf8_lossy(&result.stderr)
        );
        let shader = fs::read_to_string(generated.join(format!("ClockedVector_ode.{extension}")))
            .expect("GPU artifact");
        let result_tuple = shader.find(declaration).expect("private tuple");
        let last_result = shader.find(last_store).expect("second result");
        let publication = shader.find(range_store).expect("range publication");
        assert!(result_tuple < last_result && last_result < publication);
    }
}

/// The stable tag every undeclared-capabilities refusal carries, whichever IR
/// and whichever guard raised it.
const UNDECLARED_CODE: &str = "unsupported-feature:target-capabilities-undeclared";

/// The output file the fixture target renders. Its content template touches no
/// IR field, so the render itself cannot fail: whatever refuses a case below is
/// the acceptance gate, never a broken template.
const RENDERED_FILE: &str = "AcceptanceFixture_acceptance.txt";

/// Columns a target of `ir` may legally declare (`structured_equation_families`
/// is a DAE-only column) set permissive, so a positive control fails only if
/// the model itself is inadmissible.
fn permissive_capabilities(ir: &str) -> String {
    let mut table = String::from(
        "[capabilities]\n\
         continuous_states = true\n\
         residual_equations = true\n\
         external_functions = true\n\
         external_tables = true\n\
         random = true\n\
         initialization = true\n\
         events = true\n\
         runtime_events = true\n\
         clocks = true\n\
         dynamic_ranges = true\n\
         dynamic_derivative_subscripts = true\n",
    );
    if ir == "dae" {
        table.push_str("structured_equation_families = true\n");
    }
    table
}

struct Fixture {
    _dir: TempDir,
    model_file: PathBuf,
    target_dir: PathBuf,
    output_dir: PathBuf,
}

/// Write the model, a directory target consuming `ir`, and pick an output path.
///
/// `capabilities` is the manifest's `[capabilities]` table, or the empty string
/// for a manifest that declares none.
fn fixture(ir: &str, capabilities: &str) -> Fixture {
    fixture_reading(ir, &[stage_of(ir)], "{{ model_name }}\n", capabilities)
}

/// [`fixture`] with the stages the manifest declares it reads and the body of
/// its one template.
fn fixture_reading(ir: &str, reads: &[&str], template: &str, capabilities: &str) -> Fixture {
    let dir = tempdir().expect("tempdir");
    let model_file = dir.path().join("AcceptanceFixture.mo");
    fs::write(&model_file, FIXTURE).expect("write model fixture");

    let target_dir = dir.path().join("acceptance_target");
    fs::create_dir_all(&target_dir).expect("create target directory");
    fs::write(target_dir.join("acceptance.txt.jinja"), template).expect("write target template");
    fs::write(
        target_dir.join("target.toml"),
        format!(
            "version = 1\n\
             ir = \"{ir}\"\n\
             reads = {reads:?}\n\
             name = \"acceptance-fixture\"\n\
             description = \"acceptance-surface fixture\"\n\
             \n\
             {capabilities}\
             \n\
             [[files]]\n\
             path = \"{{{{ model_name }}}}_acceptance.txt\"\n\
             template = \"acceptance.txt.jinja\"\n",
        ),
    )
    .expect("write target manifest");

    let output_dir = dir.path().join("out");
    Fixture {
        _dir: dir,
        model_file,
        target_dir,
        output_dir,
    }
}

fn compile_target(fixture: &Fixture) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(&fixture.model_file)
        .arg("--target")
        .arg(&fixture.target_dir)
        .arg("--output")
        .arg(&fixture.output_dir)
        .output()
        .expect("run rumoca compile --target")
}

/// Assert the target renders its file: the control that keeps each refusal
/// below from passing for the wrong reason.
fn assert_target_renders(ir: &str) {
    let fixture = fixture(ir, &permissive_capabilities(ir));
    let output = compile_target(&fixture);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "a declared `{ir}` target must render (status {:?}):\n{stderr}",
        output.status.code()
    );
    assert!(
        fixture.output_dir.join(RENDERED_FILE).is_file(),
        "a declared `{ir}` target must write {RENDERED_FILE}:\n{stderr}"
    );
}

/// Assert the target is refused with the acceptance code, before any byte of
/// the artifact reaches the filesystem.
fn assert_target_refused(ir: &str) {
    let fixture = fixture(ir, "");
    let output = compile_target(&fixture);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        !output.status.success(),
        "an undeclared `{ir}` target must not render:\n{stdout}"
    );
    assert!(
        stderr.contains(UNDECLARED_CODE),
        "the refusal must carry `{UNDECLARED_CODE}`:\n{stderr}"
    );
    assert!(
        !fixture.output_dir.exists(),
        "a refused `{ir}` target must leave no output directory at {}",
        fixture.output_dir.display()
    );
    assert!(
        !stdout.contains("AcceptanceFixture"),
        "a refused `{ir}` target must not publish rendered content:\n{stdout}"
    );
}

/// The `solve` family was the gap this suite closes: `parse_target_manifest`
/// already refused an undeclared `dae`/`fmi`/`algorithm-code` manifest, and the
/// LSP's own Solve render path already demanded the table, but the CLI and
/// library target paths rendered an undeclared `solve` target without ever
/// reaching `validate_solve_target_capabilities`.
#[test]
fn solve_target_without_a_capabilities_table_is_refused() {
    assert_target_refused("solve");
}

#[test]
fn solve_target_with_a_capabilities_table_renders() {
    assert_target_renders("solve");
}

#[test]
fn dae_target_without_a_capabilities_table_is_refused() {
    assert_target_refused("dae");
}

#[test]
fn dae_target_with_a_capabilities_table_renders() {
    assert_target_renders("dae");
}

#[test]
fn flat_target_needs_no_capabilities_table() {
    // Flat templates carry no capability obligation: the Flat render context
    // proves its own contract (`rumoca::codegen::EC007`). Refusing them for a
    // missing table would be refusal with no rule behind it.
    let fixture = fixture("flat", "");
    let output = compile_target(&fixture);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "a flat target has no capability obligation (status {:?}):\n{stderr}",
        output.status.code()
    );
    assert!(
        fixture.output_dir.join(RENDERED_FILE).is_file(),
        "a flat target must render {RENDERED_FILE}:\n{stderr}"
    );
}

/// The shipped registry must stay renderable through the same entry point: the
/// refusal above must not have caught a built-in target.
#[test]
fn builtin_flat_targets_still_render() {
    let dir = tempdir().expect("tempdir");
    let model_file = dir.path().join("AcceptanceFixture.mo");
    fs::write(&model_file, FIXTURE).expect("write model fixture");
    for target in ["flat-modelica", "base-modelica"] {
        let out_dir = dir.path().join(target);
        let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
            .arg("compile")
            .arg(&model_file)
            .arg("--target")
            .arg(target)
            .arg("--output")
            .arg(&out_dir)
            .output()
            .expect("run rumoca compile --target");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.status.success(),
            "built-in target `{target}` must still render (status {:?}):\n{stderr}",
            output.status.code()
        );
        assert!(
            rendered_any_file(&out_dir),
            "built-in target `{target}` wrote no file:\n{stderr}"
        );
    }
}

/// A Modelica-source target prints `when` chains and algorithm sections as
/// the source wrote them (MLS §8.3.5, §11.1), so the printed class keeps its
/// event semantics and compiles again on its own.
#[test]
fn builtin_flat_targets_print_when_and_algorithms() {
    let source = "model FlatEventFixture
  Real x(start = 1, fixed = true);
  Real v(start = 0, fixed = true);
  Real y;
  discrete Integer bounces(start = 0, fixed = true);
equation
  der(x) = v;
  der(v) = -9.81;
  when x < 0 then
    reinit(v, -0.8*pre(v));
    bounces = pre(bounces) + 1;
  elsewhen time > 10 then
    bounces = 0;
  end when;
algorithm
  y := 2*x;
end FlatEventFixture;
";
    let dir = tempdir().expect("tempdir");
    let model_file = dir.path().join("FlatEventFixture.mo");
    fs::write(&model_file, source).expect("write model fixture");
    for (target, file) in [
        ("flat-modelica", "FlatEventFixture_flat.mo"),
        ("base-modelica", "FlatEventFixture_base.mo"),
    ] {
        let out_dir = dir.path().join(target);
        let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
            .arg("compile")
            .arg(&model_file)
            .arg("--target")
            .arg(target)
            .arg("--output")
            .arg(&out_dir)
            .output()
            .expect("run rumoca compile --target");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "`{target}` must render:\n{stderr}");
        let printed = fs::read_to_string(out_dir.join(file)).expect("printed model");
        for expected in [
            "when ",
            "reinit(",
            "elsewhen ",
            "end when;",
            "algorithm",
            ":= ",
        ] {
            assert!(
                printed.contains(expected),
                "`{target}` output lacks `{expected}`:\n{printed}"
            );
        }
    }
    let flat = dir.path().join("flat-modelica/FlatEventFixture_flat.mo");
    let alone = dir.path().join("alone");
    fs::create_dir(&alone).expect("alone dir");
    fs::copy(&flat, alone.join("FlatEventFixture_flat.mo")).expect("copy printed class");
    let recompiled = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(alone.join("FlatEventFixture_flat.mo"))
        .arg("--emit")
        .arg("dae-json")
        .output()
        .expect("recompile the printed class");
    let stderr = String::from_utf8_lossy(&recompiled.stderr);
    assert!(
        recompiled.status.success(),
        "the printed class must compile on its own:\n{stderr}\n{}",
        fs::read_to_string(&flat).unwrap_or_default()
    );
}

fn rendered_any_file(dir: &Path) -> bool {
    fs::read_dir(dir)
        .map(|entries| entries.flatten().any(|entry| entry.path().is_file()))
        .unwrap_or(false)
}

/// Base Modelica has no `each`: a scalar attribute value of an array takes
/// `fill`, with or without `each` (MLS §7.2.5), and an array value is written
/// as it is. The checked type the DAE holds for the attribute tells them apart.
#[test]
fn base_modelica_keeps_an_array_value_of_an_attribute() {
    let source = "model M
  parameter Real b[3] = {1, 2, 3};
  Real h[3](min = cat(1, {b[1]}, b[2:3]), start = b + fill(1, 3), each nominal = 2 * b[1]);
  Real k[3](start = 2 * b[1], max = max(b));
equation
  der(h) = -k;
  der(k) = h;
end M;
";
    let compiled = rumoca::Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .expect("compile");
    let files = rumoca::render_target_files(&compiled, "M", "base-modelica", None).expect("render");
    for expected in [
        "min = cat(1, {b[1]}, b[2:3]), start = (b + fill(1, 3)), nominal = fill((2 * b[1]), 3)",
        "Real k[3](max = fill(max(b), 3), start = fill((2 * b[1]), 3))",
    ] {
        assert!(files[0].content.contains(expected), "{}", files[0].content);
    }
}

/// A flat-modelica class must compile on its own: it defines every function
/// its equations call (#1006). The output is recompiled alone, in a directory
/// holding nothing but that file, so no source next to it can supply a
/// missing definition.
#[test]
fn flat_modelica_output_defines_the_functions_it_calls_and_recompiles_alone() {
    let source = "function Parts
  input Real x;
  output Real first;
  output Real unused;
  output Real last;
algorithm
  first := x;
  unused := 0;
  last := x;
end Parts;

function Square
  input Real x;
  output Real y;
protected
  Real terms[2];
  Real first;
  Real last;
  Integer axis;
algorithm
  (first, , last) := Parts(x);
  terms := {0, 0};
  axis := 1;
  while axis <= 2 loop
    terms[axis] := first*last;
    axis := axis + 1;
  end while;
  y := sum(terms);
  for i in 1:(if x > 0 then 1 else 0) loop
    y := y + first;
  end for;
end Square;

model M
  Real x;
equation
  x = Square(time);
end M;
";
    let dir = tempdir().expect("tempdir");
    let input = dir.path().join("input");
    fs::create_dir(&input).expect("input dir");
    let model_file = input.join("M.mo");
    fs::write(&model_file, source).expect("write model fixture");
    let generated = dir.path().join("generated");
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(&model_file)
        .arg("--target")
        .arg("flat-modelica")
        .arg("--output")
        .arg(&generated)
        .output()
        .expect("run rumoca compile --target flat-modelica");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "flat-modelica must render:\n{stderr}"
    );
    let flat = fs::read_to_string(generated.join("M_flat.mo")).expect("M_flat.mo");
    assert!(
        flat.contains("function Square")
            && flat.contains("terms[axis] :=")
            && flat.contains("(first, , last) := Parts(x)")
            && flat.contains("end while;")
            && flat.contains("then 1 else 0")
            && flat.contains("end Square;"),
        "the class must preserve the called function and its indexed assignment:\n{flat}"
    );
    let alone = dir.path().join("alone");
    fs::create_dir(&alone).expect("alone dir");
    fs::write(alone.join("M_flat.mo"), &flat).expect("copy M_flat.mo");
    let recompiled = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("compile")
        .arg(alone.join("M_flat.mo"))
        .arg("--emit")
        .arg("dae-json")
        .output()
        .expect("recompile M_flat.mo");
    let stderr = String::from_utf8_lossy(&recompiled.stderr);
    assert!(
        recompiled.status.success(),
        "M_flat.mo must recompile on its own (status {:?}):\n{stderr}\n{flat}",
        recompiled.status.code()
    );
}

/// The compiler stage a target view is built from, for manifests a test
/// builds with a variable `ir`.
fn stage_of(ir: &str) -> &'static str {
    match ir {
        "flat" => "flat",
        "dae" => "dae",
        "ast" => "ast",
        _ => "solve",
    }
}

/// A target is compiled only as far as the latest stage it reads (#1007):
/// flat-modelica reads Flat alone, so a model whose DAE is refused still
/// renders through it, while base-modelica, which also reads the DAE, keeps
/// refusing it with the DAE's own diagnostic.
#[test]
fn a_flat_only_target_is_not_stopped_by_a_dae_refusal_it_does_not_read() {
    let source = "model M
  Real x(start = 1, fixed = true);
equation
  der(x*x) = 1;
end M;
";
    let dir = tempdir().expect("tempdir");
    let model_file = dir.path().join("M.mo");
    fs::write(&model_file, source).expect("write model fixture");
    let compile = |args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_rumoca"))
            .arg("compile")
            .arg(&model_file)
            .args(args)
            .output()
            .expect("run rumoca compile")
    };
    let flat_out = dir.path().join("flat");
    let flat = compile(&[
        "--target",
        "flat-modelica",
        "--output",
        flat_out.to_str().unwrap(),
    ]);
    let stderr = String::from_utf8_lossy(&flat.stderr);
    assert!(
        flat.status.success(),
        "flat-modelica reads only Flat:\n{stderr}"
    );
    assert!(
        flat_out.join("M_flat.mo").is_file(),
        "flat-modelica wrote M_flat.mo:\n{stderr}"
    );

    let dae = compile(&["--emit", "dae-json"]);
    let stderr = String::from_utf8_lossy(&dae.stderr);
    assert!(
        !dae.status.success() && stderr.contains("ED019"),
        "the DAE refuses:\n{stderr}"
    );

    let base_out = dir.path().join("base");
    let base = compile(&[
        "--target",
        "base-modelica",
        "--output",
        base_out.to_str().unwrap(),
    ]);
    let stderr = String::from_utf8_lossy(&base.stderr);
    assert!(
        !base.status.success() && stderr.contains("ED019"),
        "base-modelica reads the DAE, so it keeps the DAE refusal:\n{stderr}"
    );
}

/// A Solve target gets the DAE, and the facts derived from it, exactly when
/// its manifest declares it reads the DAE (#1007), and its Solve artifacts
/// either way. A template that reads an undeclared stage is refused by the
/// strict environment, writing nothing, instead of printing empty values.
#[test]
fn a_solve_target_reads_the_dae_only_when_it_declares_it() {
    let render = |reads: &[&str], template: &str| {
        let fixture = fixture_reading("solve", reads, template, &permissive_capabilities("solve"));
        // Named like a built-in on purpose: the name never selects the
        // context, the declaration does.
        let manifest = fixture.target_dir.join("target.toml");
        let named = fs::read_to_string(&manifest)
            .expect("read target manifest")
            .replace("name = \"acceptance-fixture\"", "name = \"wgsl-ode\"");
        fs::write(&manifest, named).expect("write target manifest");
        let output = compile_target(&fixture);
        let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
        let rendered = fs::read_to_string(fixture.output_dir.join(RENDERED_FILE)).ok();
        (output.status.success(), rendered, stderr)
    };
    for template in [
        "{{ dae.variables | length }}",
        "{{ solve_variables | length }}",
        "{{ solve_parameter_defaults | length }}",
    ] {
        let (ok, rendered, stderr) = render(&["solve"], template);
        assert!(
            !ok && rendered.is_none() && stderr.contains("undefined"),
            "`{template}` reads the undeclared DAE and is refused:\n{stderr}"
        );
        let (ok, rendered, stderr) = render(&["dae", "solve"], template);
        assert!(
            ok && rendered.is_some(),
            "`{template}` renders once the DAE is declared:\n{stderr}"
        );
    }
    // The artifacts are present without the DAE: the one state of the
    // fixture has one full-Jacobian row, which default artifacts lack.
    let (ok, rendered, stderr) = render(&["solve"], "{{ solve_full_jacobian_rows | length }}");
    assert!(ok, "a Solve-only target renders:\n{stderr}");
    assert_eq!(rendered.as_deref(), Some("1"), "{stderr}");
}
