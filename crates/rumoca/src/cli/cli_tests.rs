use super::*;
use clap::CommandFactory;
use rumoca_compile::compile::{FailureAnchor, ModelFailureDiagnostic};
use rumoca_core::{Label, SourceMap};
use rumoca_core::{SourceId, Span};
use std::io::Write;
use tempfile::NamedTempFile;

/// A diagnostic that carried no label is a compiler bug, and the report says
/// so: a missing label never becomes a stated "not in source".
#[test]
fn compile_failure_report_handles_missing_primary_label() {
    let failure = ModelFailureDiagnostic {
        model_name: "Broken".to_string(),
        phase: None,
        error_code: Some("ZZ999".to_string()),
        error: "phase failed before labeling source".to_string(),
        anchor: FailureAnchor::from_label(None),
        secondary_labels: Vec::new(),
        notes: Vec::new(),
    };
    let report = build_compile_failure_report(&failure, &SourceMap::new());
    let rendered = format!("{report:?}");

    assert!(rendered.contains("ZZ999"));
    assert!(rendered.contains("missing a primary source label"));
}

/// A failure stated to have no place in the source renders plainly: its code
/// and message, with no internal-compiler note.
#[test]
fn compile_failure_report_renders_a_failure_not_in_source_plainly() {
    let failure = ModelFailureDiagnostic {
        model_name: "Nope".to_string(),
        phase: None,
        error_code: Some("ER100".to_string()),
        error: "Nope is not defined".to_string(),
        anchor: FailureAnchor::NotInSource,
        secondary_labels: Vec::new(),
        notes: Vec::new(),
    };
    let rendered = format!(
        "{:?}",
        build_compile_failure_report(&failure, &SourceMap::new())
    );

    assert!(
        rendered.contains("[ER100] Nope is not defined"),
        "{rendered}"
    );
    assert!(!rendered.contains("internal compiler"), "{rendered}");
}

#[test]
fn compile_failure_report_handles_missing_label_source() {
    let failure = ModelFailureDiagnostic {
        model_name: "Broken".to_string(),
        phase: None,
        error_code: Some("ZZ998".to_string()),
        error: "phase emitted stale source id".to_string(),
        anchor: FailureAnchor::At(Label::primary(Span::from_offsets(
            SourceId::from_source_name("rumoca_main_tests_source_99.mo"),
            0,
            1,
        ))),
        secondary_labels: Vec::new(),
        notes: Vec::new(),
    };
    let report = build_compile_failure_report(&failure, &SourceMap::new());
    let rendered = format!("{report:?}");

    assert!(rendered.contains("ZZ998"));
    assert!(rendered.contains("references a missing source file"));
}

/// A label pointing into a file other than the one the report renders cannot
/// become a miette label — miette draws one source per report — so it must
/// survive as a note naming a one-based `file:line:col`. Dropping it is the
/// silent loss this renderer exists to prevent.
#[test]
fn compile_failure_report_names_a_label_from_another_file() {
    let mut source_map = SourceMap::new();
    let anchor_source = source_map.add("anchor.mo", "model A\n  Real x;\nend A;\n");
    let other_source = source_map.add("other.mo", "connector C\n  Real e;\nend C;\n");
    let failure = ModelFailureDiagnostic {
        model_name: "A".to_string(),
        phase: None,
        error_code: Some("ZZ997".to_string()),
        error: "two files, one report".to_string(),
        anchor: FailureAnchor::At(
            Label::primary(Span::from_offsets(anchor_source, 10, 14)).with_message("used here"),
        ),
        // `Real e;` starts at byte 14 of other.mo: line 2, column 3 one-based.
        secondary_labels: vec![
            Label::secondary(Span::from_offsets(other_source, 14, 20))
                .with_message("declared here"),
        ],
        notes: vec!["MLS §9.1: connectors must match".to_string()],
    };
    let report = build_compile_failure_report(&failure, &source_map);
    let rendered = format!("{report:?}");

    assert!(rendered.contains("ZZ997"), "{rendered}");
    assert!(rendered.contains("used here"), "{rendered}");
    assert!(
        rendered.contains("declared here: ") && rendered.contains("other.mo:2:3"),
        "the cross-file label must survive as a one-based location: {rendered}"
    );
    assert!(
        rendered.contains("MLS §9.1: connectors must match"),
        "the diagnostic note must reach the CLI: {rendered}"
    );
}

#[test]
fn parse_eval_at_spec_reads_named_state_and_time() {
    let (overrides, t) = parse_eval_at_spec("x=1.0,inductor.i=-3@0.5").expect("parse");
    assert_eq!(
        overrides,
        vec![("x".to_string(), 1.0), ("inductor.i".to_string(), -3.0)]
    );
    assert_eq!(t, 0.5);
}

#[test]
fn parse_eval_at_spec_defaults_time_to_zero_and_allows_no_assignments() {
    let (overrides, t) = parse_eval_at_spec("x=1,y=2").expect("parse without time");
    assert_eq!(
        overrides,
        vec![("x".to_string(), 1.0), ("y".to_string(), 2.0)]
    );
    assert_eq!(t, 0.0);

    // Discovery run: no assignments, just a time — lists state names.
    let (empty, t_only) = parse_eval_at_spec("@1.5").expect("parse time-only");
    assert!(empty.is_empty());
    assert_eq!(t_only, 1.5);
}

#[test]
fn parse_eval_at_spec_rejects_positional_and_bad_values() {
    // Positional (bare number) is rejected: states must be named.
    assert!(parse_eval_at_spec("1.0,2.0@0.5").is_err());
    assert!(parse_eval_at_spec("x=oops@0.5").is_err());
    assert!(parse_eval_at_spec("=1.0@0.5").is_err());
    assert!(parse_eval_at_spec("x=1.0@later").is_err());
}

#[test]
fn expand_trace_filter_expands_short_phase_aliases() {
    assert_eq!(expand_trace_filter("dae"), "rumoca_phase_dae=debug");
    assert_eq!(
        expand_trace_filter("dae:trace,structural"),
        "rumoca_phase_dae=trace,rumoca_phase_structural=debug"
    );
    assert_eq!(
        expand_trace_filter("resolve:debug,solve:info"),
        "rumoca_phase_resolve=debug,rumoca_phase_solve=info"
    );
}

/// The backend-neutral simulation driver traces under `rumoca_solver::driver`,
/// not under a concrete backend's namespace (SPEC_0029 §3b). The `bdf` alias
/// must keep pointing at the bdf backend's own target.
#[test]
fn expand_trace_filter_exposes_backend_neutral_driver_target() {
    assert_eq!(expand_trace_filter("driver"), "rumoca_solver::driver=debug");
    assert_eq!(
        expand_trace_filter("driver:trace"),
        "rumoca_solver::driver=trace"
    );
    assert_eq!(
        expand_trace_filter("bdf"),
        "rumoca_solver::fmi_me::bdf=debug"
    );
    assert_eq!(
        expand_trace_filter("driver"),
        format!("{}=debug", rumoca_solver::DRIVER_TRACE_TARGET),
        "the `driver` alias must track the constant the driver actually traces under"
    );
    assert!(TRACE_LONG_HELP.contains("::driver"));
}

#[test]
fn expand_trace_filter_passes_through_unknown_and_raw_directives() {
    // Full EnvFilter directives (with `=` or `::`) are not aliases -> unchanged.
    assert_eq!(
        expand_trace_filter("rumoca_phase_dae::profile=debug"),
        "rumoca_phase_dae::profile=debug"
    );
    assert_eq!(expand_trace_filter("info"), "info");
    // Mixed alias + raw directive.
    assert_eq!(
        expand_trace_filter("dae:debug,rumoca_phase_dae::profile=debug"),
        "rumoca_phase_dae=debug,rumoca_phase_dae::profile=debug"
    );
}

#[test]
fn cli_parses_sim_inspect_flags() {
    let cli = Cli::try_parse_from([
        "rumoca",
        "sim",
        "Ball.mo",
        "--model",
        "Ball",
        "--inspect",
        "eval",
        "--at",
        "v=1.0@0.5",
    ])
    .expect("parse sim --inspect");
    match cli.command {
        Commands::Sim(args) => {
            assert_eq!(args.inspect, Some(InspectKind::Eval));
            assert_eq!(args.at.as_deref(), Some("v=1.0@0.5"));
        }
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn cli_parses_objective_gradient_inspect() {
    let cli = Cli::try_parse_from([
        "rumoca",
        "sim",
        "Steady.mo",
        "--model",
        "Steady",
        "--inspect",
        "objective-gradient",
        "--objective",
        "z",
        "--at",
        "x=4.5,w=3@0",
        "--grad-mode",
        "adjoint",
        "--format",
        "json",
    ])
    .expect("parse sim --inspect objective-gradient");
    match cli.command {
        Commands::Sim(args) => {
            assert_eq!(args.inspect, Some(InspectKind::ObjectiveGradient));
            assert_eq!(args.objective.as_deref(), Some("z"));
            assert_eq!(args.grad_mode, GradMode::Adjoint);
            assert_eq!(args.format, InspectFormat::Json);
        }
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn cli_objective_gradient_defaults_to_forward() {
    let cli = Cli::try_parse_from([
        "rumoca",
        "sim",
        "Steady.mo",
        "--model",
        "Steady",
        "--inspect",
        "objective-gradient",
        "--objective",
        "x",
    ])
    .expect("parse sim --inspect objective-gradient (defaults)");
    match cli.command {
        Commands::Sim(args) => assert_eq!(args.grad_mode, GradMode::Forward),
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn cli_parses_configured_sim_command() {
    let cli = Cli::try_parse_from([
        "rumoca",
        "sim",
        "--config",
        "examples/interactive/quadrotor/rumoca-scenario.acro.toml",
    ])
    .expect("parse sim --config");
    match cli.command {
        Commands::Sim(args) => {
            assert_eq!(
                args.config.as_deref(),
                Some("examples/interactive/quadrotor/rumoca-scenario.acro.toml")
            );
            assert!(args.command.is_none());
        }
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn cli_parses_direct_sim_command() {
    let cli = Cli::try_parse_from([
        "rumoca", "sim", "Ball.mo", "--model", "Ball", "--t-end", "10", "--dt", "0.01",
    ])
    .expect("parse direct sim");
    match cli.command {
        Commands::Sim(args) => {
            assert_eq!(args.model_file.as_deref(), Some("Ball.mo"));
            assert_eq!(args.model_options.model.as_deref(), Some("Ball"));
            assert_eq!(args.t_end, Some(10.0));
            assert_eq!(args.dt, Some(0.01));
            assert!(args.config.is_none());
        }
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[cfg(feature = "scheduled-sim")]
#[test]
fn configured_sim_model_name_prefers_cli_override_without_config_model() {
    let model_path = std::path::Path::new("Fallback.mo");

    assert_eq!(
        configured_model_name(Some("Some.Model"), None, model_path),
        "Some.Model"
    );
}

#[cfg(feature = "scheduled-sim")]
#[test]
fn configured_sim_model_name_uses_config_before_file_stem() {
    let config_model = rumoca_sim::scenario_config::ModelConfig {
        file: "Configured.mo".to_string(),
        name: "Configured.Model".to_string(),
    };
    let model_path = std::path::Path::new("Fallback.mo");

    assert_eq!(
        configured_model_name(None, Some(&config_model), model_path),
        "Configured.Model"
    );
}

#[test]
fn cli_parses_sim_init_command() {
    let cli = Cli::try_parse_from(["rumoca", "sim", "init"]).expect("parse sim init");
    match cli.command {
        Commands::Sim(args) => match args.command {
            Some(SimSubcommand::Init) => {}
            other => panic!("expected sim init, got {other:?}"),
        },
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn cli_parses_sim_check_config_forms() {
    let cli = Cli::try_parse_from(["rumoca", "sim", "check", "rum.toml"])
        .expect("parse sim check positional config");
    match cli.command {
        Commands::Sim(args) => match args.command {
            Some(SimSubcommand::Check(check)) => {
                assert_eq!(
                    check
                        .config_path()
                        .expect("positional sim check config should resolve"),
                    "rum.toml"
                );
            }
            other => panic!("expected sim check, got {other:?}"),
        },
        other => panic!("expected sim command, got {other:?}"),
    }

    let cli = Cli::try_parse_from(["rumoca", "sim", "check", "--config", "alt.toml"])
        .expect("parse sim check flag config");
    match cli.command {
        Commands::Sim(args) => match args.command {
            Some(SimSubcommand::Check(check)) => {
                assert_eq!(
                    check
                        .config_path()
                        .expect("flag sim check config should resolve"),
                    "alt.toml"
                );
            }
            other => panic!("expected sim check, got {other:?}"),
        },
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn cli_parses_sim_bench_command() {
    let cli = Cli::try_parse_from([
        "rumoca",
        "sim",
        "bench",
        "--config",
        "examples/interactive/quadrotor/rumoca-scenario.acro.toml",
        "--iterations",
        "3",
        "--solver",
        "bdf",
    ])
    .expect("parse sim bench");
    match cli.command {
        Commands::Sim(args) => match args.command {
            Some(SimSubcommand::Bench(bench)) => {
                assert_eq!(
                    bench.config.as_deref(),
                    Some("examples/interactive/quadrotor/rumoca-scenario.acro.toml")
                );
                assert_eq!(bench.iterations, 3);
                assert_eq!(bench.solver, Some(SimulateSolverMode::Bdf));
            }
            other => panic!("expected sim bench, got {other:?}"),
        },
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn completions_are_generated_from_clap_and_cover_all_subcommands() {
    // clap_complete generates from the live command tree, so every subcommand —
    // including ones the old hand-maintained spec dropped (`targets`, `cache`) —
    // must appear, and stay in sync automatically.
    let fish = completion_script(CompletionShell::Fish)
        .unwrap_or_else(|err| panic!("fish completions should generate: {err}"));
    for subcommand in ["compile", "sim", "fmt", "lint", "targets", "cache"] {
        assert!(
            fish.contains(subcommand),
            "fish completions should mention `{subcommand}`"
        );
    }
    // The `--inspect` flag (sim) should be completed too.
    assert!(fish.contains("inspect"));

    // Other shells generate without panicking and are non-empty.
    for shell in [
        CompletionShell::Bash,
        CompletionShell::Zsh,
        CompletionShell::PowerShell,
    ] {
        let script = completion_script(shell)
            .unwrap_or_else(|err| panic!("{shell:?} completions should generate: {err}"));
        assert!(!script.is_empty());
    }
}

#[test]
fn cli_parses_targets_command() {
    let cli = Cli::try_parse_from(["rumoca", "targets", "--json"]).expect("parse targets --json");
    match cli.command {
        Commands::Targets(args) => assert!(args.json),
        other => panic!("expected targets command, got {other:?}"),
    }
}

#[test]
fn compile_help_unifies_outputs_under_target() {
    let mut command = Cli::command();
    let compile = command
        .find_subcommand_mut("compile")
        .expect("compile subcommand");
    let help = compile.render_long_help().to_string();

    assert!(!help.contains("--backend"));
    assert!(!help.contains("--template-file"));
    assert!(!help.contains("--template-ir"));
    // Three separated concerns: --emit (dumps), --target (codegen), --phase (.jinja IR).
    assert!(help.contains("--emit"));
    assert!(help.contains("--target"));
    assert!(help.contains("--phase"));
    assert!(help.contains("a built-in target"));
    // --emit enumerates every stage/format possibility (clap [possible values]).
    for value in ["dae-mo", "dae-json", "solve-json"] {
        assert!(help.contains(value), "--emit help should list {value}");
    }
    // The review's #1 fix: --target points users at `rumoca targets`.
    assert!(help.contains("rumoca targets"));
}

#[test]
fn compile_phase_maps_to_template_ir() {
    assert_eq!(TemplateIr::from(CompilePhase::Solve), TemplateIr::Solve);
    assert_eq!(TemplateIr::from(CompilePhase::Dae), TemplateIr::Dae);
    assert_eq!(TemplateIr::from(CompilePhase::Flat), TemplateIr::Flat);
    assert_eq!(TemplateIr::from(CompilePhase::Ast), TemplateIr::Ast);
}

#[test]
fn cli_parses_compile_manifest_target() {
    let cli = Cli::try_parse_from([
        "rumoca", "compile", "model.mo", "--model", "M", "--target", "c-ode", "--output", "out",
    ])
    .expect("parse compile target");
    match cli.command {
        Commands::Compile(args) => {
            assert_eq!(args.input.options.model.as_deref(), Some("M"));
            assert_eq!(args.target.as_deref(), Some("c-ode"));
            assert_eq!(args.output, Some(PathBuf::from("out")));
        }
        other => panic!("expected compile command, got {other:?}"),
    }
}

#[test]
fn cli_parses_compile_builtin_manifest_target() {
    let cli = Cli::try_parse_from([
        "rumoca", "compile", "model.mo", "--model", "M", "--target", "c-ode", "--output",
        "model.py",
    ])
    .expect("parse compile template target");
    match cli.command {
        Commands::Compile(args) => {
            assert_eq!(args.input.options.model.as_deref(), Some("M"));
            assert_eq!(args.target.as_deref(), Some("c-ode"));
            assert_eq!(args.output, Some(PathBuf::from("model.py")));
        }
        other => panic!("expected compile command, got {other:?}"),
    }
}

#[test]
fn cli_parses_compile_emit_dump() {
    let cli = Cli::try_parse_from([
        "rumoca",
        "compile",
        "model.mo",
        "--model",
        "M",
        "--emit",
        "solve-json",
        "--output",
        "solve.json",
    ])
    .expect("parse compile --emit dump");
    match cli.command {
        Commands::Compile(args) => {
            assert_eq!(args.input.options.model.as_deref(), Some("M"));
            assert_eq!(args.emit, Some(EmitTarget::SolveJson));
            assert_eq!(args.target, None);
            assert_eq!(args.output, Some(PathBuf::from("solve.json")));
        }
        other => panic!("expected compile command, got {other:?}"),
    }
}

#[test]
fn compile_flag_separation_is_enforced() {
    // --emit and --target are mutually exclusive (don't overload --target).
    assert!(
        Cli::try_parse_from([
            "rumoca", "compile", "m.mo", "--emit", "dae-mo", "--target", "c-ode"
        ])
        .is_err()
    );
    // --phase requires --target (it only picks the IR fed to a .jinja).
    assert!(Cli::try_parse_from(["rumoca", "compile", "m.mo", "--phase", "flat"]).is_err());
    // --phase + a .jinja --target parses.
    assert!(
        Cli::try_parse_from([
            "rumoca", "compile", "m.mo", "--phase", "flat", "--target", "t.jinja"
        ])
        .is_ok()
    );
    // every <stage>-<format> dump value is accepted.
    for value in [
        "ast-json",
        "flat-mo",
        "flat-json",
        "dae-mo",
        "dae-json",
        "solve-json",
        "provenance-json",
    ] {
        assert!(
            Cli::try_parse_from(["rumoca", "compile", "m.mo", "--emit", value]).is_ok(),
            "--emit {value} should parse"
        );
    }
    // solve-mo is intentionally not a value (no Modelica form).
    assert!(Cli::try_parse_from(["rumoca", "compile", "m.mo", "--emit", "solve-mo"]).is_err());
}

#[test]
fn cli_rejects_compile_backend_option() {
    let err = Cli::try_parse_from(["rumoca", "compile", "model.mo", "--backend", "c-ode"])
        .expect_err("backend option was unified into target");
    assert!(
        err.to_string().contains("unexpected argument '--backend'"),
        "old backend option should not parse: {err}"
    );
}

#[test]
fn compile_rejects_bare_json_flag() {
    // The old `--json` boolean is gone; JSON is selected via `--emit <stage>-json`.
    assert!(Cli::try_parse_from(["rumoca", "compile", "model.mo", "--json"]).is_err());
}

#[test]
fn cli_rejects_old_export_commands() {
    for command in ["export-fmu", "export-embedded-c"] {
        let err = Cli::try_parse_from(["rumoca", command]).expect_err("export command removed");
        assert!(
            err.to_string().contains("unrecognized subcommand"),
            "old command should not parse: {err}"
        );
    }
}

#[test]
fn infer_model_from_single_top_level_class() {
    let mut file = NamedTempFile::new().expect("temp file");
    writeln!(
        file,
        "model OnlyOne\n  Real x;\nequation\n  der(x)=1;\nend OnlyOne;"
    )
    .expect("write");
    let model = infer_model_name(file.path().to_str().expect("utf8 path")).expect("infer");
    assert_eq!(model, "OnlyOne");
}

#[test]
fn infer_model_by_file_stem_when_multiple_candidates() {
    let dir = tempfile::tempdir().expect("temp dir");
    let path = dir.path().join("Preferred.mo");
    std::fs::write(
        &path,
        "model Alternate\n  Real x;\nend Alternate;\nmodel Preferred\n  Real y;\nend Preferred;",
    )
    .expect("write");
    let model = infer_model_name(path.to_str().expect("utf8 path")).expect("infer");
    assert_eq!(model, "Preferred");
}

#[test]
fn infer_model_errors_when_ambiguous() {
    let mut file = NamedTempFile::new().expect("temp file");
    writeln!(
        file,
        "model Alpha\n  Real x;\nend Alpha;\nmodel Beta\n  Real y;\nend Beta;"
    )
    .expect("write");
    let error = infer_model_name(file.path().to_str().expect("utf8 path"))
        .expect_err("should fail without explicit model");
    assert!(
        error.to_string().contains("Pass --model <NAME>"),
        "unexpected error: {error}"
    );
}

#[test]
fn infer_model_from_recovered_parse_broken_file() {
    let mut file = NamedTempFile::new().expect("temp file");
    writeln!(file, "model Broken").expect("write");
    writeln!(file, "  Real x").expect("write");
    writeln!(file, "end Broken;").expect("write");
    let model = infer_model_name(file.path().to_str().expect("utf8 path"))
        .expect("recovery parser should preserve top-level model name");
    assert_eq!(model, "Broken");
}

/// `rumoca compile --retain-parameter-guards` reaches the DAE construction.
#[test]
fn compile_flag_retains_parameter_guards() {
    let dir = tempfile::tempdir().expect("temp dir");
    let path = dir.path().join("Conv.mo");
    std::fs::write(
        &path,
        "model Conv\n  parameter Boolean conv = false;\n  Real q(start = 1, fixed = true);\n  \
         Real a;\nequation\n  der(q) = -a;\n  if conv then\n    a = q^2;\n  else\n    \
         a = 0;\n  end if;\nend Conv;\n",
    )
    .expect("write");
    let path = path.to_str().expect("utf8 path");
    for (flag, conditionals) in [(None, 0), (Some("--retain-parameter-guards"), 1)] {
        let cli = Cli::try_parse_from(["rumoca", "compile", path].into_iter().chain(flag))
            .expect("parse compile");
        let Commands::Compile(args) = cli.command else {
            panic!("expected compile command");
        };
        let (result, _) = compile_with_inferred_model(&args.input, false).expect("compile");
        let json = result.to_json().expect("DAE JSON");
        assert_eq!(json.matches("\"conditional\"").count(), conditionals);
    }
}

#[test]
fn split_path_list_parses_multiple_entries() {
    let joined =
        std::env::join_paths([PathBuf::from("libA"), PathBuf::from("libB")]).expect("join paths");
    let parsed = split_path_list(Some(joined));
    assert_eq!(parsed, vec!["libA".to_string(), "libB".to_string()]);
}

#[test]
fn merged_source_root_paths_prefers_cli_then_env_and_dedups() {
    let cli = vec!["/tmp/rootA".to_string(), "/tmp/rootA".to_string()];
    let env_modelica = vec!["/tmp/rootB".to_string(), "/tmp/rootA".to_string()];
    let merged = merge_source_root_path_sources(&cli, &env_modelica);
    assert_eq!(
        merged,
        vec!["/tmp/rootA".to_string(), "/tmp/rootB".to_string()]
    );
}

#[test]
fn cli_error_report_preserves_compiler_diagnostics() {
    let error = anyhow::Error::new(CompilerError::ParseError("bad package layout".to_string()));
    let report = build_cli_error_report(&error);
    let rendered = format!("{report:?}");
    assert!(
        rendered.contains("E004"),
        "compiler errors should render via miette with their diagnostic code: {rendered}"
    );
    assert!(
        rendered.contains("bad package layout"),
        "compiler error message should be preserved: {rendered}"
    );
}

#[test]
fn cli_error_report_wraps_generic_errors_in_miette() {
    let error = anyhow::anyhow!("plain failure");
    let report = build_cli_error_report(&error);
    let rendered = format!("{report:?}");
    assert!(
        rendered.contains("plain failure"),
        "generic errors should still render through miette: {rendered}"
    );
}

#[test]
fn compile_target_flat_modelica_uses_flat_template_context() {
    let source = r#"
        model Test
          Real x(start = 0);
        equation
          der(x) = 1;
        end Test;
    "#;
    let result = Compiler::new()
        .model("Test")
        .compile_str(source, "Test.mo")
        .expect("model should compile");
    let output = tempfile::tempdir().expect("temp output dir");

    crate::target_manifest::compile_target(
        &result,
        "Test",
        "flat-modelica",
        Some(output.path().to_path_buf()),
        None,
        rumoca_ir_galec::package::EmissionPolicy::reviewable(),
        None,
    )
    .expect("flat-modelica target should render");

    let rendered =
        std::fs::read_to_string(output.path().join("Test_flat.mo")).expect("read output");
    assert!(
        rendered.contains("class Test"),
        "flat-modelica output should contain the rendered flat model: {rendered}"
    );
}

/// SPEC_0008: a simulation failure must reach a CLI user with its stable code.
/// Flattening the typed error (`anyhow::Error::msg` / `anyhow!("…: {e}")`)
/// discards the `EL0xx`/`ES0xx`/`EX0xx` identity the LSP already publishes, so
/// both `sim` surfaces render it as `[CODE] message`.
#[test]
fn compile_to_value_dumps_the_parser_tree_before_resolution_and_flat_after() {
    // The AST dump is the parser's tree of the source alone, so a base class
    // nothing provides does not stop it; the Flat dump still resolves the
    // model's closure and names the missing class.
    let source = "model Unresolved\n  extends Missing.Base;\n  Real x(start = 1);\n\
                  equation\n  der(x) = -x;\nend Unresolved;\n";
    let compile_args = |emit: &str| {
        let cli = Cli::try_parse_from(["rumoca", "compile", "Unresolved.mo", "--emit", emit])
            .expect("parse compile --emit");
        let Commands::Compile(args) = cli.command else {
            panic!("expected the compile command");
        };
        args
    };

    let ast = compile_to_value(&compile_args("ast-json"), source)
        .expect("the AST dump needs no name resolution");
    assert!(
        ast["classes"]["Unresolved"].is_object(),
        "the dump is the parsed stored definition, got {ast}"
    );

    let error = compile_to_value(&compile_args("flat-mo"), source)
        .expect_err("the Flat dump resolves the closure");
    assert!(
        error.to_string().contains("Missing.Base"),
        "the Flat failure names the missing base class: {error}"
    );

    let plain = "model Plain\n  Real x(start = 1);\nequation\n  der(x) = -x;\nend Plain;\n";
    let cli = Cli::try_parse_from(["rumoca", "compile", "Plain.mo", "--emit", "flat-mo"])
        .expect("parse compile --emit flat-mo");
    let Commands::Compile(args) = cli.command else {
        panic!("expected the compile command");
    };
    let flat = compile_to_value(&args, plain).expect("flat-mo renders");
    assert_eq!(flat["format"], "modelica");
    assert!(
        flat["source"].as_str().unwrap_or("").contains("der(x)"),
        "the Modelica render keeps the equation, got {flat}"
    );
}

#[test]
fn simulate_to_value_failure_carries_its_spec_0008_code() {
    // A model with nothing to solve compiles but declines deterministically in
    // solve lowering, so this pins the rendering without depending on solver
    // numerics.
    let source = "model Empty\nend Empty;\n";
    let cli = Cli::try_parse_from(["rumoca", "sim", "Empty.mo"]).expect("parse direct sim");
    let Commands::Sim(args) = cli.command else {
        panic!("expected the sim command");
    };

    let error = simulate_to_value(&args, source).expect_err("empty model must fail to simulate");
    let message = error.to_string();
    let Some((code, _)) = message
        .strip_prefix('[')
        .and_then(|rest| rest.split_once(']'))
    else {
        panic!("simulation failure must render its code as `[CODE] message`: {message}");
    };
    let digits = code.trim_start_matches(|c: char| c.is_ascii_uppercase());
    assert!(
        code.starts_with('E') && digits.len() == 3 && digits.chars().all(|c| c.is_ascii_digit()),
        "expected a SPEC_0008 mnemonic such as `[EL005]`, got `[{code}]` in: {message}"
    );
}

#[test]
fn simulation_failure_error_renders_the_code_prefix() {
    let error = simulation_failure_error(
        rumoca_sim::SimulationDiagnosticError::InvalidOverride {
            message: "`k` is not a parameter of this model".to_string(),
        },
        None,
    );

    assert_eq!(
        error.to_string(),
        "[EX003] `k` is not a parameter of this model"
    );
}

/// `--solver` must offer exactly the solvers the rest of the pipeline runs.
///
/// The flag is validated by clap against its own value enum, while every
/// free-text route (scenario `sim.solver`, `experiment(Solver=...)`) is
/// validated by `rumoca_core::canonical_solver_name`. If the two lists drift, a
/// name is accepted on one entry point and reported on the other — which is the
/// split this wave removed.
#[test]
fn the_solver_flag_offers_exactly_the_solvers_the_tree_runs() {
    let mut flag_values: Vec<String> = SimulateSolverMode::value_variants()
        .iter()
        .filter_map(|mode| {
            clap::ValueEnum::to_possible_value(mode).map(|value| value.get_name().to_string())
        })
        .collect();
    flag_values.sort();

    let mut authority: Vec<String> = rumoca_core::SOLVER_NAMES
        .iter()
        .map(|name| (*name).to_string())
        .collect();
    authority.sort();

    assert_eq!(
        flag_values, authority,
        "--solver values and rumoca_core::SOLVER_NAMES must name the same solvers"
    );

    let cli = Cli::command();
    let sim = cli.find_subcommand("sim").unwrap();
    let bench = sim.find_subcommand("bench").unwrap();
    for command in [sim, bench] {
        let solver = command
            .get_arguments()
            .find(|arg| arg.get_id() == "solver")
            .unwrap();
        let mut names: Vec<_> = solver
            .get_possible_values()
            .into_iter()
            .map(|v| v.get_name().to_owned())
            .collect();
        names.sort();
        assert_eq!(
            names,
            authority,
            "solver choices for {}",
            command.get_name()
        );
    }

    // And each flag value round-trips through the authority unchanged.
    for mode in SimulateSolverMode::value_variants() {
        let label = mode.as_label();
        assert_eq!(rumoca_core::canonical_solver_name(label), Ok(label));
    }
}

#[test]
fn cli_parses_trajectory_objective_flags() {
    let cli = Cli::try_parse_from([
        "rumoca",
        "sim",
        "Fit.mo",
        "--model",
        "Fit",
        "--inspect",
        "objective-gradient",
        "--integral",
        "x",
        "--integral",
        "y",
        "--terminal",
        "x",
        "--fit-data",
        "measured.csv",
        "--wrt",
        "a,b",
        "--grad-mode",
        "adjoint",
        "--checkpoint-budget",
        "4096",
    ])
    .expect("parse trajectory objective flags");
    match cli.command {
        Commands::Sim(args) => {
            assert_eq!(args.inspect, Some(InspectKind::ObjectiveGradient));
            assert_eq!(args.integral, ["x", "y"]);
            assert_eq!(args.terminal, ["x"]);
            assert_eq!(args.fit_data.as_deref(), Some(Path::new("measured.csv")));
            assert_eq!(args.wrt, ["a", "b"]);
            assert_eq!(args.grad_mode, GradMode::Adjoint);
            assert_eq!(args.checkpoint_budget, Some(4096));
        }
        other => panic!("expected sim command, got {other:?}"),
    }
}

#[test]
fn cli_rejects_a_steady_objective_beside_a_trajectory_term() {
    for flag in ["--integral", "--terminal", "--fit-data"] {
        let error = Cli::try_parse_from([
            "rumoca",
            "sim",
            "Fit.mo",
            "--inspect",
            "objective-gradient",
            "--objective",
            "x",
            flag,
            "x",
        ])
        .expect_err("a steady and a trajectory objective conflict");
        assert_eq!(
            error.kind(),
            clap::error::ErrorKind::ArgumentConflict,
            "{flag}"
        );
    }
}

#[test]
fn cli_parses_the_new_inspection_kinds() {
    for (name, kind) in [
        ("trajectory-sensitivity", InspectKind::TrajectorySensitivity),
        ("linearize", InspectKind::Linearize),
    ] {
        let cli = Cli::try_parse_from(["rumoca", "sim", "M.mo", "--inspect", name])
            .unwrap_or_else(|error| panic!("parse --inspect {name}: {error}"));
        match cli.command {
            Commands::Sim(args) => assert_eq!(args.inspect, Some(kind)),
            other => panic!("expected sim command, got {other:?}"),
        }
    }
}

/// A direct simulation reads only the DAE and the experiment annotations of
/// its compile result, so it releases the flat model, which grows with every
/// scalarized equation, before preparation instead of keeping it alive
/// through preparation and the run.
#[test]
fn simulation_input_releases_the_flat_model_and_keeps_the_dae() {
    let source = "model M\n  Real x(start = 1, fixed = true);\nequation\n  der(x) = -x;\n  annotation(experiment(StopTime = 2));\nend M;\n";
    let result = Compiler::new()
        .model("M")
        .compile_str_dae(source, "M.mo")
        .expect("compile the decay model");
    assert!(
        !result.flat.variables.is_empty(),
        "the compile result carries its flat model"
    );
    let flat = std::sync::Arc::downgrade(&result.flat);
    let dae = std::sync::Arc::clone(&result.dae);

    let input = simulation_input(result);

    assert!(flat.upgrade().is_none(), "the flat model is freed");
    assert!(std::sync::Arc::ptr_eq(&input.dae, &dae));
    assert_eq!(input.experiment_stop_time, Some(2.0));
}

/// clap drops `requires = OWNER` when OWNER conflicts with an argument that is
/// present. Every flag that requires an owner is therefore refused next to each
/// of the owner's conflicts, instead of being accepted and never read; with its
/// owner it still parses.
#[test]
fn a_dependent_flag_is_refused_next_to_its_owners_conflicts() {
    fn parse(command: &str, args: &[&str]) -> Result<Cli, clap::Error> {
        let mut argv = vec!["rumoca", command, "model.mo", "-m", "M"];
        argv.extend_from_slice(args);
        Cli::try_parse_from(argv)
    }
    struct Owner {
        command: &'static str,
        owner: &'static [&'static str],
        dependents: &'static [&'static [&'static str]],
        conflicts: &'static [&'static [&'static str]],
    }
    let cases = [
        Owner {
            command: "compile",
            owner: &["--target", "c-ode"],
            dependents: &[
                &["--phase", "flat"],
                &["--inline-policy", "none"],
                &["--scalarize-policy", "never"],
                &["--emission-policy", "flat"],
            ],
            conflicts: &[
                &["--emit", "dae-json"],
                &["--emit-standard-modelica"],
                &["--inspect", "structure"],
            ],
        },
        Owner {
            command: "compile",
            owner: &["--inspect", "eval"],
            dependents: &[
                &["--at", "x=1@0"],
                &["--format", "json"],
                &["--objective", "x"],
                &["--grad-mode", "adjoint"],
            ],
            conflicts: &[
                &["--emit", "dae-json"],
                &["--target", "c-ode"],
                &["--emit-standard-modelica"],
            ],
        },
        Owner {
            command: "sim",
            owner: &["--inspect", "eval"],
            dependents: &[
                &["--at", "x=1@0"],
                &["--format", "json"],
                &["--objective", "x"],
                &["--grad-mode", "adjoint"],
                &["--wrt", "x"],
                &["--integral", "x"],
                &["--terminal", "x"],
                &["--fit-data", "data.csv"],
                &["--checkpoint-budget", "1024"],
            ],
            conflicts: &[&["--serve-stdio"]],
        },
    ];
    for Owner {
        command,
        owner,
        dependents,
        conflicts,
    } in cases
    {
        for dependent in dependents {
            let with_owner = [owner, *dependent].concat();
            parse(command, &with_owner)
                .unwrap_or_else(|error| panic!("{command} {with_owner:?}: {error}"));
            for conflict in conflicts {
                let args = [*dependent, *conflict].concat();
                let error = parse(command, &args)
                    .err()
                    .unwrap_or_else(|| panic!("{command} {args:?} must be refused"));
                assert_eq!(
                    error.kind(),
                    clap::error::ErrorKind::ArgumentConflict,
                    "{command} {args:?}: {error}"
                );
            }
        }
    }
}

/// `compile --list-experiments` lists the classes meant to be run, scoped to
/// `--model`, without compiling anything.
#[test]
fn compile_lists_the_experiment_classes_of_a_library() {
    let dir = tempfile::tempdir().unwrap();
    let library = dir.path().join("Lib");
    std::fs::create_dir(&library).unwrap();
    std::fs::write(
        library.join("package.mo"),
        r#"package Lib
  model Part
    Real x;
  equation
    x = undefinedName;
  end Part;
  package Examples
    model Run
      Part p;
      annotation(experiment(StopTime = 1));
    end Run;
  end Examples;
  model Top
    Real y(start = 1);
  equation
    der(y) = -y;
    annotation(experiment(StopTime = 2));
  end Top;
end Lib;
"#,
    )
    .unwrap();
    let file = library.join("package.mo").to_string_lossy().to_string();
    let root = dir.path().to_string_lossy().to_string();
    let list = |model: Option<&str>| {
        let mut compiler = Compiler::new().source_roots(std::slice::from_ref(&root));
        if let Some(model) = model {
            compiler = compiler.model(model);
        }
        compiler.experiment_models_file(&file).unwrap()
    };
    assert_eq!(list(None), vec!["Lib.Examples.Run", "Lib.Top"]);
    assert_eq!(list(Some("Lib.Examples")), vec!["Lib.Examples.Run"]);
    assert!(list(Some("Lib.Exam")).is_empty(), "a scope is a whole name");

    let cli = Cli::try_parse_from([
        "rumoca",
        "compile",
        &file,
        "--source-root",
        &root,
        "--model",
        "Lib",
        "--list-experiments",
    ])
    .expect("parse compile --list-experiments");
    match cli.command {
        Commands::Compile(args) => {
            assert!(args.list_experiments);
            run_compile(args).expect("listing compiles nothing, so Part's error is not reached");
        }
        other => panic!("expected compile command, got {other:?}"),
    }
}

/// The line that ends a simulation says when the model itself ended the run,
/// with the model's message; otherwise it reports a complete run.
#[test]
fn the_simulation_end_line_names_a_models_own_terminate() {
    let mut sim = rumoca_sim::SimResult {
        times: vec![0.0, 1.0, 1.498],
        names: vec!["x".to_string()],
        data: vec![vec![0.0, 1.0, 1.5]],
        n_states: 1,
        variable_meta: Vec::new(),
        termination: None,
        diagnostics: Vec::new(),
        matrix_outputs: Default::default(),
        work_counts: None,
    };
    assert_eq!(
        simulation_end_line(&sim),
        "Simulation complete: 3 time points, 1 variables"
    );
    sim.termination = Some(rumoca_solver::SimTermination {
        time: 1.498,
        message: "End condition reached".to_string(),
    });
    assert_eq!(
        simulation_end_line(&sim),
        "Simulation ended by the model's terminate at t=1.498: End condition reached \
         (3 time points, 1 variables)"
    );
}

#[test]
fn only_explicit_inline_or_preset_flags_replace_the_target_default() {
    use rumoca_ir_galec::package::{EmissionPolicy, InlinePolicy};
    let resolve = |flags: &[&str]| {
        let base = [
            "rumoca",
            "compile",
            "model.mo",
            "--target",
            "embedded-c-galec",
        ];
        let cli = Cli::try_parse_from(base.into_iter().chain(flags.iter().copied())).unwrap();
        let Commands::Compile(args) = cli.command else {
            panic!("expected compile")
        };
        compile_selectors::resolve_emission_policy(
            &args,
            EmissionPolicy {
                inline: InlinePolicy::All,
                ..EmissionPolicy::reviewable()
            },
        )
    };
    let target = EmissionPolicy {
        inline: InlinePolicy::All,
        ..EmissionPolicy::reviewable()
    };
    assert_eq!(resolve(&[]), target);
    assert_eq!(resolve(&["--scalarize-policy", "never"]), target);
    assert_eq!(
        resolve(&["--inline-policy", "none"]),
        EmissionPolicy::reviewable()
    );
    assert_eq!(
        resolve(&["--inline-policy", "annotated"]).inline,
        InlinePolicy::Annotated
    );
    assert_eq!(
        resolve(&["--emission-policy", "balanced"]),
        EmissionPolicy::balanced()
    );
    assert_eq!(
        resolve(&["--emission-policy", "reviewable"]),
        EmissionPolicy::reviewable()
    );
}
