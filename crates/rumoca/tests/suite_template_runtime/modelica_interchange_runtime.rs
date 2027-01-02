//! Runtime acceptance checks for the Modelica interchange targets.

mod workshop_examples;

use std::fs;
use std::process::Command;

use rumoca::{Compiler, render_target_files};
use rumoca_compile::codegen::targets::RenderedTargetFile;

const SMOKE_MODEL: &str = "Smoke";
const SMOKE_SOURCE: &str = r#"
model Smoke
  Real x(start = 1);
  parameter Real k = 2;
equation
  der(x) = -k * x;
end Smoke;
"#;

fn rendered_targets() -> Vec<(&'static str, RenderedTargetFile)> {
    let compiled = Compiler::new()
        .model(SMOKE_MODEL)
        .compile_str(SMOKE_SOURCE, "Smoke.mo")
        .expect("compile Modelica interchange fixture");
    ["base-modelica", "flat-modelica", "dae-modelica"]
        .into_iter()
        .map(|target| {
            let files = render_target_files(&compiled, SMOKE_MODEL, target, None)
                .unwrap_or_else(|error| panic!("{target} must render: {error:#}"));
            assert_eq!(files.len(), 1, "{target} must emit one source document");
            (target, files.into_iter().next().expect("one rendered file"))
        })
        .collect()
}

/// The class to load from a rendered document: Base Modelica puts the model in
/// a package of the same name (MCP-0031, grammar.md, start rule).
fn rendered_class(target: &str, model: &str) -> String {
    if target == "base-modelica" {
        format!("'{model}'.'{model}'")
    } else {
        model.to_owned()
    }
}

#[test]
fn targets_round_trip_through_the_compiler() {
    for (target, file) in rendered_targets() {
        Compiler::new()
            .model(&rendered_class(target, SMOKE_MODEL))
            .compile_str(&file.content, &file.path)
            .unwrap_or_else(|error| {
                panic!(
                    "{target} output must recompile through Rumoca: {error:#}\n{}",
                    file.content
                )
            });
    }
}

#[test]
fn array_attributes_are_broadcast_once_in_every_modelica_target() {
    let source = "model Scaled
  parameter Real p = -2;
  Real x[2](each nominal = abs(p));
equation
  der(x) = -x;
end Scaled;";
    let compiled = Compiler::new()
        .model("Scaled")
        .compile_str(source, "Scaled.mo")
        .expect("compile");
    for target in ["flat-modelica", "base-modelica", "dae-modelica"] {
        let files = render_target_files(&compiled, "Scaled", target, None).expect("render");
        let text = &files[0].content;
        assert!(text.contains("nominal = fill("), "{target}: {text}");
        assert!(
            !text.contains("each nominal") && !text.contains("fill(fill("),
            "{target}: {text}"
        );
    }
}

/// Event suppression, smoothness and source string values survive a
/// full compiler-renderer-parser round-trip instead of being reinterpreted.
#[test]
fn source_targets_preserve_semantic_wrappers_and_escaped_strings() {
    let source = r#"
model Preserved
  parameter String quoted = "a\"b";
  parameter String slash = "a\\b";
  parameter String wrapped = "\"foo\"";
  Real y = if noEvent(time > 0.5) then 1 else 0;
  Real z = smooth(0, if time > 0.5 then 1 else 0) "a \"description\"";
end Preserved;
"#;
    let compiled = Compiler::new()
        .model("Preserved")
        .compile_str(source, "Preserved.mo")
        .expect("compile source interchange fixture");
    for target in ["flat-modelica", "base-modelica", "dae-modelica"] {
        let files = render_target_files(&compiled, "Preserved", target, None).expect("render");
        let text = &files[0].content;
        for preserved in [
            "noEvent(",
            "smooth(",
            r#""a\"b""#,
            r#""a\\b""#,
            r#""\"foo\"""#,
            r#""a \"description\"""#,
        ] {
            assert!(
                text.contains(preserved),
                "{target}: lost {preserved}:\n{text}"
            );
        }
        Compiler::new()
            .model(&rendered_class(target, "Preserved"))
            .compile_str(text, &files[0].path)
            .unwrap_or_else(|error| panic!("{target} recompile: {error:#}\n{text}"));
    }
}

#[test]
fn targets_are_accepted_by_required_omc() {
    let omc_available = Command::new("omc").arg("--version").output().is_ok();
    if !super::template_runtime_policy::prerequisites_are_available(
        "OMC interchange check",
        &[("OMC", omc_available)],
    ) {
        return;
    }

    for (target, file) in rendered_targets() {
        let class = rendered_class(target, SMOKE_MODEL);
        let directory = tempfile::tempdir().expect("temporary OMC interchange directory");
        fs::write(directory.path().join(&file.path), &file.content)
            .expect("write Modelica interchange source");
        fs::write(
            directory.path().join("check.mos"),
            format!(
                "loadFile(\"{}\");\ncheckModel({class});\ngetErrorString();\n",
                file.path
            ),
        )
        .expect("write OMC interchange script");
        let output = Command::new("omc")
            .arg("check.mos")
            .current_dir(directory.path())
            .output()
            .expect("start OMC interchange check");
        let transcript = format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr),
        );
        assert!(
            output.status.success()
                && transcript.contains(&format!("Check of {class} completed successfully")),
            "OMC rejected {target} output:\n{transcript}\n{}",
            file.content,
        );
    }
}

/// The flat Modelica text `--emit flat-mo` prints for `model`, compiled from
/// `source`.
fn flat_modelica(model: &str, source: &str) -> String {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} must compile: {error:#}\n{source}"));
    let template = rumoca_compile::codegen::templates::builtin_template_source(
        "flat-modelica",
        "flat_modelica.mo.jinja",
    )
    .expect("the built-in flat-modelica template");
    compiled
        .render_template_str_with_name_and_ir(template, model, rumoca::TemplateIr::Flat)
        .unwrap_or_else(|error| panic!("{model} must print as flat Modelica: {error:#}"))
}

/// String conversions and the event and clock operators print as the Modelica
/// they are, and the printed text is a fixed point: compiled again, it prints
/// the same flat model.
#[test]
fn flat_modelica_prints_string_conversions_and_clocked_operators_as_a_fixed_point() {
    let cases = [
        (
            "Strings",
            "model Strings\n  Real x(start = 1);\nequation\n  der(x) = -x;\n  assert(x > -1, \"x = \" + String(x, significantDigits = 3) + \", n = \" + String(1));\nend Strings;\n",
            "String(",
        ),
        (
            "Sampled",
            "model Sampled\n  Boolean b;\nequation\n  b = sample(0, 0.1);\nend Sampled;\n",
            "sample(",
        ),
        (
            "Clocked",
            "model Clocked\n  Real u = time;\n  Clock c = Clock(0.1);\n  Real y;\nequation\n  y = sample(u, c);\nend Clocked;\n",
            "Clock(",
        ),
    ];
    for (model, source, printed) in cases {
        let first = flat_modelica(model, source);
        assert!(
            first.contains(printed),
            "{model} must print {printed}:\n{first}"
        );
        let second = flat_modelica(model, &first);
        assert_eq!(first, second, "{model} flat Modelica must be a fixed point");
    }
}

/// A target declares every stage its template reads, and the render context
/// holds exactly those: base-modelica reads the DAE's per-element attribute
/// facts, so rendering its template from the Flat model alone, without the
/// DAE, is refused by the strict environment instead of printing a model that
/// silently lost those facts. flat-modelica reads Flat alone and renders.
#[test]
fn a_template_cannot_read_a_stage_its_target_does_not_declare() {
    let source = "model M\n  Real x[2](each start = 1, each fixed = true);\nequation\n  der(x) = -x;\nend M;\n";
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .unwrap_or_else(|error| panic!("M must compile: {error:#}"));
    let template = |target, file| {
        rumoca_compile::codegen::templates::builtin_template_source(target, file)
            .expect("a built-in Modelica template")
    };
    let flat_only = |target, file| {
        rumoca_compile::codegen::render_flat_template_with_name(
            &compiled.flat,
            template(target, file),
            "M",
        )
    };
    let refused = flat_only("base-modelica", "base_modelica.mo.jinja")
        .expect_err("base-modelica reads the DAE it was not given");
    assert!(
        format!("{refused:#}").contains("undefined"),
        "the refusal names the undefined context: {refused:#}"
    );
    assert!(flat_only("flat-modelica", "flat_modelica.mo.jinja").is_ok());
    assert!(
        compiled
            .render_template_str_with_name_and_ir(
                template("base-modelica", "base_modelica.mo.jinja"),
                "M",
                rumoca::TemplateIr::Flat,
            )
            .is_ok(),
        "with the DAE it declares, base-modelica renders"
    );
}

#[test]
fn modelica_targets_keep_causality_only_on_top_level_variables() {
    let source = r#"
        model Gain
          input Real u;
          output Real y;
        equation
          y = 2*u;
        end Gain;
        model Outer
          input Real u;
          output Real y;
          Gain gain;
        equation
          gain.u = u;
          y = gain.y;
        end Outer;
        "#;
    let compiled = Compiler::new()
        .model("Outer")
        .compile_str(source, "Outer.mo")
        .unwrap();
    for target in ["base-modelica", "flat-modelica"] {
        let files = render_target_files(&compiled, "Outer", target, None)
            .unwrap_or_else(|error| panic!("{target} must render: {error:#}"));
        let text = &files[0].content;
        for decl in [
            "input Real u",
            "output Real y",
            "Real 'gain.u'",
            "Real 'gain.y'",
        ] {
            assert!(
                text.lines().any(|line| line.trim_start().starts_with(decl)),
                "{target} must declare {decl} with its original interface role:\n{text}"
            );
        }
    }
}

#[test]
fn quoted_top_level_dots_are_not_component_boundaries() {
    let source =
        "model Dotted input Real 'a.b'; output Real 'x.y'; equation 'x.y' = 'a.b'; end Dotted;";
    let compiled = Compiler::new()
        .model("Dotted")
        .compile_str(source, "Dotted.mo")
        .unwrap();
    for target in ["flat-modelica", "base-modelica", "dae-modelica"] {
        let files = render_target_files(&compiled, "Dotted", target, None).unwrap();
        let text = &files[0].content;
        for decl in ["input Real 'a.b'", "output Real 'x.y'"] {
            assert!(text.contains(decl), "{target} {text}");
        }
        Compiler::new()
            .model(&rendered_class(target, "Dotted"))
            .compile_str(text, &files[0].path)
            .unwrap();
    }
}
