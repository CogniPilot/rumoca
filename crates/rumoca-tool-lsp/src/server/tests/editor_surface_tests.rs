//! Editor-surface handler coverage: the shared per-handler assertions that
//! `workspace_query_tests` reuses against a fully warmed workspace, plus the
//! workspace command-dispatch and scenario-config reload surfaces.
//!
//! Request-scoped timing surfaces live in the sibling modules:
//! `completion_surface_tests`, `hover_definition_timing_tests`,
//! `code_lens_tests`, `compile_unit_source_tests` and
//! `source_root_load_diagnostic_tests`.

use super::*;
use rumoca_compile::compile::PhaseResult;

pub(super) async fn assert_formatting_wraps_handler(
    server: &ModelicaLanguageServer,
    formatting_uri: &Url,
) {
    let formatting = server
        .formatting(DocumentFormattingParams {
            text_document: TextDocumentIdentifier {
                uri: formatting_uri.clone(),
            },
            options: FormattingOptions::default(),
            work_done_progress_params: WorkDoneProgressParams::default(),
        })
        .await
        .expect("formatting should succeed")
        .expect("formatting should return an edit");
    assert_eq!(formatting.len(), 1);
    assert!(
        formatting[0].new_text.ends_with("end F;\n"),
        "formatting should insert the default final newline"
    );
}

pub(super) async fn assert_document_links_and_inlay_hints(
    server: &ModelicaLanguageServer,
    surface_uri: &Url,
) {
    let links = server
        .document_link(DocumentLinkParams {
            text_document: TextDocumentIdentifier {
                uri: surface_uri.clone(),
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("document links should succeed")
        .expect("document links response");
    assert!(
        links.iter().any(|link| {
            link.target
                .as_ref()
                .is_some_and(|target| target.as_str().starts_with("https://example.com/docs"))
        }),
        "document links should include the external URL"
    );
    assert!(
        links.iter().any(|link| {
            link.target
                .as_ref()
                .is_some_and(|target| target.as_str().ends_with("/Lib/package.mo"))
        }),
        "document links should include the quoted file path"
    );

    let hints = server
        .inlay_hint(InlayHintParams {
            text_document: TextDocumentIdentifier {
                uri: surface_uri.clone(),
            },
            range: Range {
                start: Position::new(0, 0),
                end: Position::new(20, 0),
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
        })
        .await
        .expect("inlay hints should succeed")
        .expect("inlay hints response");
    assert!(
        hints.iter().any(|hint| matches!(
            &hint.label,
            InlayHintLabel::String(label) if label.contains("[2x3]")
        )),
        "inlay hints should include the array-dimension hint"
    );
    // Parameter-name hints default off (`rumoca.inlayHints.parameterNames` =
    // "none"): the array-dimension type hint above is always on, but no
    // parameter-name hint may appear until the setting is raised.
    assert!(
        !hints
            .iter()
            .any(|hint| hint.kind == Some(InlayHintKind::PARAMETER)),
        "parameter-name hints must be off by default: {hints:?}"
    );

    // Raising the setting to "all" turns builtin parameter-name hints back on.
    // The shared surface uses a single-argument `sin` call (now suppressed), so
    // exercise a two-argument builtin on a dedicated document.
    *server.parameter_name_hint_mode.write().await = handlers::ParameterNameHintMode::All;
    let raised_uri =
        Url::from_file_path(new_temp_dir("param-hints").join("raised.mo")).expect("file uri");
    {
        let mut session = server.session.write().await;
        session.update_document(
            &session_document_uri_key(&raised_uri),
            "model R\n  Real y;\n  Real v;\nequation\n  y = atan2(v, 2 * v);\nend R;\n",
        );
    }
    let raised_hints = server
        .inlay_hint(InlayHintParams {
            text_document: TextDocumentIdentifier {
                uri: raised_uri.clone(),
            },
            range: Range {
                start: Position::new(0, 0),
                end: Position::new(20, 0),
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
        })
        .await
        .expect("inlay hints should succeed")
        .expect("inlay hints response");
    assert!(
        raised_hints.iter().any(|hint| {
            hint.kind == Some(InlayHintKind::PARAMETER)
                && matches!(&hint.label, InlayHintLabel::String(label) if label == "y:")
        }),
        "raising the setting should emit builtin parameter-name hints: {raised_hints:?}"
    );
    *server.parameter_name_hint_mode.write().await = handlers::ParameterNameHintMode::None;
}

pub(super) async fn assert_code_actions_wrap_handler(
    server: &ModelicaLanguageServer,
    formatting_uri: &Url,
) {
    let mut diagnostic_session = Session::default();
    let diagnostics = handlers::compute_diagnostics(
        BROKEN_ACTION_SOURCE,
        "input.mo",
        Some(&mut diagnostic_session),
    );
    let range = diagnostics
        .iter()
        .find(|diag| diag.code.as_ref() == Some(&NumberOrString::String("ET001".to_string())))
        .map(|diag| diag.range)
        .expect("ET001 diagnostic range");
    let actions = server
        .code_action(CodeActionParams {
            text_document: TextDocumentIdentifier {
                uri: formatting_uri.clone(),
            },
            range,
            context: CodeActionContext {
                diagnostics,
                only: None,
                trigger_kind: Some(CodeActionTriggerKind::INVOKED),
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("code action should succeed")
        .expect("code actions should exist");
    assert!(
        actions.iter().any(|action| matches!(
            action,
            CodeActionOrCommand::CodeAction(code_action)
                if code_action.title.contains("Replace `startdt` with `start`")
        )),
        "code actions should surface the unknown-modifier fix"
    );
}

#[test]
fn execute_command_dispatches_safe_scenario_command() {
    run_async_test(async {
        let workspace_root = new_temp_dir("execute-command");
        let workspace_uri = Url::from_directory_path(&workspace_root).expect("workspace uri");
        let service = new_test_service();
        let server = service.inner();
        server
            .initialize(InitializeParams {
                root_uri: Some(workspace_uri),
                ..InitializeParams::default()
            })
            .await
            .expect("initialize should succeed");

        let response = server
            .execute_command(ExecuteCommandParams {
                command: "rumoca.scenario.getSimulationConfig".to_string(),
                arguments: vec![serde_json::json!({
                    "workspaceRoot": workspace_root.display().to_string(),
                    "model": "Ball",
                    "fallback": {
                        "solver": "auto",
                        "tEnd": 10.0,
                        "dt": null,
                        "outputDir": "",
                        "sourceRootPaths": [],
                    },
                })],
                work_done_progress_params: WorkDoneProgressParams::default(),
            })
            .await
            .expect("execute command should succeed")
            .expect("execute command should return a payload");
        assert_eq!(
            response
                .get("effective")
                .and_then(|value| value.get("solver")),
            Some(&serde_json::json!("auto"))
        );
    });
}

#[test]
fn execute_command_dispatches_workspace_target_catalog_command() {
    run_async_test(async {
        let workspace_root = new_temp_dir("execute-workspace-target-command");
        let workspace_uri = Url::from_directory_path(&workspace_root).expect("workspace uri");
        let service = new_test_service();
        let server = service.inner();
        server
            .initialize(InitializeParams {
                root_uri: Some(workspace_uri),
                ..InitializeParams::default()
            })
            .await
            .expect("initialize should succeed");

        let response = server
            .execute_command(ExecuteCommandParams {
                command: "rumoca.workspace.getBuiltinTargets".to_string(),
                arguments: Vec::new(),
                work_done_progress_params: WorkDoneProgressParams::default(),
            })
            .await
            .expect("execute command should succeed")
            .expect("execute command should return a payload");
        let targets = response
            .as_array()
            .expect("target catalog should serialize to an array");
        assert!(
            targets.iter().any(|target| {
                target.get("id").and_then(serde_json::Value::as_str) == Some("c-ode")
            }),
            "workspace target catalog should include the checked Solve C built-in"
        );
    });
}

#[test]
fn reload_scenario_config_rewarms_durable_libraries_when_paths_change() {
    run_async_test(async {
        let workspace_root = new_temp_dir("reload-scenario-config-source-root-reset");
        let focus = workspace_root.join("Root.mo");
        let source_root_a = write_test_source_root(&workspace_root, "LibA");
        let source_root_b = write_test_source_root(&workspace_root, "LibB");
        std::fs::write(
            &focus,
            "model Root\n  Real x(start=0);\nequation\n  der(x) = 1;\nend Root;\n",
        )
        .expect("write focus");

        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(workspace_root.clone());
        *server.initial_source_root_paths.write().await =
            vec![source_root_a.to_string_lossy().to_string()];
        *server.source_root_paths.write().await = vec![source_root_a.to_string_lossy().to_string()];

        {
            let mut session = server.session.write().await;
            session.update_document(
                &focus.to_string_lossy(),
                &std::fs::read_to_string(&focus).expect("read focus"),
            );
        }

        server
            .compile_model_for_simulation("Root", &focus.to_string_lossy())
            .await
            .expect("initial simulation compile should succeed");
        {
            let source_root_key = canonical_path_key(&source_root_a.to_string_lossy());
            let source_set_key =
                source_root_source_set_key(source_root_a.to_string_lossy().as_ref());
            let source_root_epoch = server.session.read().await.source_root_state_epoch();
            server
                .load_source_root_if_current(
                    source_root_a.to_string_lossy().as_ref(),
                    &source_root_key,
                    &source_set_key,
                    None,
                    source_root_epoch,
                    SourceRootIndexingReason::CompletionImports,
                )
                .await
                .expect("source-root load should succeed")
                .expect("source root should load");
        }

        *server.initial_source_root_paths.write().await =
            vec![source_root_b.to_string_lossy().to_string()];
        server.reload_scenario_config().await;

        assert!(
            server.simulation_compile_cache.read().await.is_empty(),
            "changing effective source-root paths must flush simulation cache"
        );
        assert!(
            server
                .session
                .read()
                .await
                .is_source_root_path_loaded(&canonical_path_key(&source_root_b.to_string_lossy())),
            "changing effective source-root paths should immediately rewarm durable roots"
        );
        assert!(
            wait_for_namespace_cache_prewarm(server)
                .await
                .iter()
                .any(|item| item == "LibB.A"),
            "changing effective source-root paths should also prewarm namespace completion for the new durable root"
        );
        let source_root_path_keys = server
            .source_root_paths
            .read()
            .await
            .iter()
            .map(|path| canonical_path_key(path))
            .collect::<Vec<_>>();
        assert_eq!(
            source_root_path_keys,
            vec![canonical_path_key(&source_root_b.to_string_lossy())],
            "reloaded scenario config should publish the updated source-root path set"
        );
    });
}

#[test]
fn reload_scenario_config_uses_open_document_for_workspace_config_focus() {
    run_async_test(async {
        let workspace_root = new_temp_dir("reload-workspace-config-focused-document");
        let focus_dir = workspace_root.join("examples/control");
        std::fs::create_dir_all(&focus_dir).expect("mkdir focus dir");
        let base_root = workspace_root.join("lib/Base");
        let scoped_root = workspace_root.join("lib/Control");
        let child_root = focus_dir.join("local/Child");
        std::fs::create_dir_all(&base_root).expect("mkdir base root");
        std::fs::create_dir_all(&scoped_root).expect("mkdir scoped root");
        std::fs::create_dir_all(&child_root).expect("mkdir child root");
        std::fs::write(
            workspace_root.join("rumoca-workspace.toml"),
            r#"
source_roots = ["lib/Base"]

[source_root_scopes."examples/control"]
source_roots = ["lib/Control"]
"#,
        )
        .expect("write root workspace config");
        std::fs::write(
            focus_dir.join("rumoca-workspace.toml"),
            r#"source_roots = ["local/Child"]"#,
        )
        .expect("write child workspace config");
        let focus = focus_dir.join("Plant.mo");
        std::fs::write(&focus, "model Plant\nend Plant;\n").expect("write focus");

        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(workspace_root.clone());
        server
            .did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem {
                    uri: Url::from_file_path(&focus).expect("focus uri"),
                    language_id: "modelica".to_string(),
                    version: 1,
                    text: std::fs::read_to_string(&focus).expect("read focus"),
                },
            })
            .await;

        let view = server
            .source_view_for_uri(&Url::from_file_path(&focus).unwrap())
            .await
            .unwrap()
            .expect("scoped view");
        let paths = view.source_root_paths.read().await.clone();
        let expected_paths = [
            base_root.as_path(),
            scoped_root.as_path(),
            child_root.as_path(),
        ]
        .into_iter()
        .map(|path| {
            std::fs::canonicalize(path)
                .expect("canonical source root")
                .to_string_lossy()
                .to_string()
        })
        .collect::<Vec<_>>();
        assert_eq!(paths, expected_paths);

        server
            .did_close(DidCloseTextDocumentParams {
                text_document: TextDocumentIdentifier {
                    uri: Url::from_file_path(&focus).expect("focus uri"),
                },
            })
            .await;

        let paths = server.source_root_paths.read().await.clone();
        let expected_paths = vec![
            std::fs::canonicalize(&base_root)
                .expect("canonical base root")
                .to_string_lossy()
                .to_string(),
        ];
        assert_eq!(
            paths, expected_paths,
            "did_close should remove closed documents from workspace-config focus"
        );
    });
}

#[test]
fn independent_scoped_roots_do_not_mix_two_open_library_versions() {
    run_async_test(async {
        let root = new_temp_dir("isolated-focused-roots");
        let a = root.join("a");
        let b = root.join("b");
        for (dir, constant, model) in [(&a, "a", "UsesA"), (&b, "b", "UsesB")] {
            std::fs::create_dir_all(dir.join("libs/Lib")).unwrap();
            std::fs::write(
                dir.join("rumoca-workspace.toml"),
                "replace_source_roots = true\nsource_roots = [\"libs/Lib\"]",
            )
            .unwrap();
            std::fs::write(
                dir.join("libs/Lib/package.mo"),
                format!("within ; package Lib constant Real {constant}=1; end Lib;"),
            )
            .unwrap();
            std::fs::write(
                dir.join(format!("{model}.mo")),
                format!("model {model} Real x; equation x=Lib.{constant}; end {model};"),
            )
            .unwrap();
        }
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        let inputs = [(a.join("UsesA.mo"), "UsesA"), (b.join("UsesB.mo"), "UsesB")];
        for (path, _) in &inputs {
            let uri = Url::from_file_path(path).unwrap();
            server
                .did_open(DidOpenTextDocumentParams {
                    text_document: TextDocumentItem {
                        uri,
                        language_id: "modelica".into(),
                        version: 1,
                        text: std::fs::read_to_string(path).unwrap(),
                    },
                })
                .await;
        }
        for (path, model) in inputs.iter().chain(inputs.iter().rev()) {
            let uri = Url::from_file_path(path).unwrap();
            let view = server
                .source_view_for_uri(&uri)
                .await
                .unwrap()
                .expect("scoped view");
            let roots = view.source_root_paths.read().await.clone();
            assert_eq!(roots.len(), 1);
            assert!(Path::new(&roots[0]).starts_with(path.parent().unwrap()));
            let text = std::fs::read_to_string(path).unwrap();
            view.ensure_source_roots_loaded_with_paths(&text, &path.to_string_lossy(), &roots)
                .await;
            let report = view
                .session
                .write()
                .await
                .compile_model_strict_reachable_with_recovery(model);
            assert!(
                matches!(report.requested_result, Some(PhaseResult::Success(_))),
                "{model}: {report:?}"
            );
        }
        assert!(
            server.source_root_paths.read().await.is_empty(),
            "root must not union scoped paths"
        );
    });
}

#[test]
fn focused_scope_excludes_foreign_open_library_and_keeps_selected_local_overlays() {
    run_async_test(async {
        let root = new_temp_dir("focused-root-open-overlay-isolation");
        std::fs::create_dir_all(root.join("a")).unwrap();
        std::fs::create_dir_all(root.join("vendor/A/Lib")).unwrap();
        std::fs::create_dir_all(root.join("vendor/B/Lib")).unwrap();
        std::fs::write(root.join("rumoca-workspace.toml"),
            "[source_root_scopes.a]\nsource_roots=[\"vendor/A/Lib\"]\n[source_root_scopes.b]\nsource_roots=[\"vendor/B/Lib\"]").unwrap();
        let foreign = root.join("vendor/B/Lib/package.mo");
        let selected = root.join("vendor/A/Lib/package.mo");
        let helper = root.join("a/Helper.mo");
        let main = root.join("a/UsesA.mo");
        let base = root.join("UsesForeign.mo");
        let external_dir = new_temp_dir("intentionally-focused-external-source");
        let external = external_dir.join("External.mo");
        let external_text = "model External Real q; equation q=1; end External;";
        std::fs::write(&external, external_text).unwrap();
        let foreign_text = "within ; package Lib constant Real b=2; end Lib;";
        let selected_disk = "within ; package Lib constant Real a=1; end Lib;";
        let selected_edit = "within ; package Lib constant Real a=3; end Lib;";
        let helper_text = "within ; package Helper constant Real c=4; end Helper;";
        let main_text =
            "model UsesA Real x(start=0,fixed=true); equation der(x)=Lib.a+Helper.c; end UsesA;";
        let base_text = "model UsesForeign Real x; equation x=Lib.b; end UsesForeign;";
        for (path, text) in [
            (&foreign, foreign_text),
            (&selected, selected_disk),
            (&helper, helper_text),
            (&main, main_text),
            (&base, base_text),
        ] {
            std::fs::write(path, text).unwrap();
        }
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        // Directly opening LibB before its scope has ever run must not make it
        // visible to a different workspace model. Focused inspection of LibB
        // itself remains possible. LibA's unsaved overlay and local helper must
        // remain visible to A's semantic view.
        for (path, text) in [
            (&foreign, foreign_text),
            (&selected, selected_edit),
            (&helper, helper_text),
            (&main, main_text),
            (&base, base_text),
            (&external, external_text),
        ] {
            let uri = Url::from_file_path(path).unwrap();
            server
                .did_open(DidOpenTextDocumentParams {
                    text_document: TextDocumentItem {
                        uri,
                        language_id: "modelica".into(),
                        version: 1,
                        text: text.to_string(),
                    },
                })
                .await;
        }
        let foreign_view = server
            .source_view_for_uri(&Url::from_file_path(&foreign).unwrap())
            .await
            .unwrap()
            .unwrap();
        assert!(
            foreign_view
                .session
                .read()
                .await
                .get_document(&foreign.to_string_lossy())
                .is_some()
        );
        let external_view = server
            .source_view_for_uri(&Url::from_file_path(&external).unwrap())
            .await
            .unwrap()
            .unwrap();
        assert!(
            external_view
                .session
                .read()
                .await
                .get_document(&external.to_string_lossy())
                .is_some()
        );
        let a_view = server
            .source_view_for_uri(&Url::from_file_path(&main).unwrap())
            .await
            .unwrap()
            .unwrap();
        {
            let session = a_view.session.read().await;
            assert!(session.get_document(&foreign.to_string_lossy()).is_none());
            assert!(session.get_document(&helper.to_string_lossy()).is_some());
            assert!(session.get_document(&external.to_string_lossy()).is_none());
            assert_eq!(
                session
                    .get_document(&selected.to_string_lossy())
                    .unwrap()
                    .content
                    .as_ref(),
                selected_edit
            );
        }
        let roots = a_view.source_root_paths.read().await.clone();
        a_view
            .ensure_source_roots_loaded_with_paths(main_text, &main.to_string_lossy(), &roots)
            .await;
        let report = a_view
            .session
            .write()
            .await
            .compile_model_strict_reachable_with_recovery("UsesA");
        let Some(PhaseResult::Success(compiled)) = report.requested_result else {
            panic!("scope A did not compile: {report:?}");
        };
        let opts = SimOptions {
            t_end: 1.0,
            dt: Some(0.1),
            solver_mode: SimSolverMode::RkLike,
            ..Default::default()
        };
        let sim = rumoca_sim::simulate_dae_with_diagnostics(&compiled.dae, &opts).unwrap();
        let x = sim.names.iter().position(|name| name == "x").unwrap();
        assert!(
            (sim.data[x].last().unwrap() - 7.0).abs() < 1e-7,
            "selected and helper overlays determine x"
        );
        let base_view = server
            .source_view_for_uri(&Url::from_file_path(&base).unwrap())
            .await
            .unwrap()
            .unwrap();
        assert!(
            base_view
                .session
                .read()
                .await
                .get_document(&foreign.to_string_lossy())
                .is_none()
        );
        let report = base_view
            .session
            .write()
            .await
            .compile_model_strict_reachable_with_recovery("UsesForeign");
        assert!(
            !matches!(report.requested_result, Some(PhaseResult::Success(_))),
            "foreign library leaked into base"
        );
    });
}

#[test]
fn nested_workspace_declarations_exclude_overlays_before_and_after_focus_changes() {
    run_async_test(async {
        let root = new_temp_dir("nested-workspace-overlay");
        let nested = root.join("b");
        let lib = root.join("vendor/Lib");
        std::fs::create_dir_all(&nested).unwrap();
        std::fs::create_dir_all(&lib).unwrap();
        std::fs::write(
            nested.join("rumoca-workspace.toml"),
            "source_roots=['../vendor/Lib']",
        )
        .unwrap();
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        server.reload_scenario_config().await;
        let package = lib.join("package.mo");
        let package_key = package.to_string_lossy().to_string();
        let mut change = SessionChange::default();
        change.set_file_text(&package_key, "package Lib constant Real k=8; end Lib;");
        server.session.write().await.apply_change(change);
        let outside = Url::from_file_path(root.join("M.mo")).unwrap();
        let inside = Url::from_file_path(nested.join("M.mo")).unwrap();
        for (uri, visible) in [(&outside, false), (&inside, true), (&outside, false)] {
            let view = server.source_view_for_uri(uri).await.unwrap().unwrap();
            assert_eq!(
                view.session
                    .read()
                    .await
                    .get_document(&package_key)
                    .is_some(),
                visible
            );
        }
        server.scoped_source_views.lock().await.clear();
        let view = server.source_view_for_uri(&outside).await.unwrap().unwrap();
        assert!(
            view.session
                .read()
                .await
                .get_document(&package_key)
                .is_none()
        );
    });
}

#[test]
fn selected_simulation_dispatch_checks_revision_task_model_and_options() {
    run_async_test(async {
        let root = new_temp_dir("selected-run-dispatch");
        let path = root.join("rumoca-scenario.m.toml");
        let model = root.join("M.mo");
        let source =
            "model M parameter Real p=1; Real x(start=0,fixed=true); equation der(x)=p; end M;";
        let text = "[rumoca]\nversion='1'\ntask='simulate'\n[model]\nname='M'\nfile='M.mo'\n[parameters]\np=3.0\n";
        std::fs::write(&path, text).unwrap();
        std::fs::write(&model, source).unwrap();
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        server.reload_scenario_config().await;
        server
            .session
            .write()
            .await
            .update_document(&model.to_string_lossy(), source);
        let request = serde_json::json!({
            "uri": Url::from_file_path(&path).unwrap(),
            "expectedContent": text,
            "model":"M",
            "settings":{"tEnd":1.0,"dt":0.1,"solver":"RK_Like"}
        });
        let dispatch = |payload| {
            server.execute_command(ExecuteCommandParams {
                command: "rumoca.scenario.simulate".into(),
                arguments: vec![payload],
                work_done_progress_params: WorkDoneProgressParams::default(),
            })
        };
        for (field, bad) in [
            ("/expectedContent", serde_json::json!("stale")),
            ("/model", serde_json::json!("N")),
            ("/settings/solver", serde_json::json!("rk-wrong")),
            ("/settings/dt", serde_json::json!(-0.1)),
        ] {
            let mut changed = request.clone();
            *changed.pointer_mut(field).unwrap() = bad;
            let reply = dispatch(changed).await.unwrap().unwrap();
            assert_eq!(reply["ok"], false, "{reply}");
        }
        let reply = dispatch(request.clone()).await.unwrap().unwrap();
        assert_eq!(reply["ok"], true, "{reply}");
        let payload = &reply["payload"];
        assert_eq!(payload["simDetails"]["requested"]["solver"], "rk-like");
        let x = payload["names"]
            .as_array()
            .unwrap()
            .iter()
            .position(|name| name == "x")
            .unwrap();
        let end = payload["allData"][x + 1]
            .as_array()
            .unwrap()
            .last()
            .unwrap()
            .as_f64()
            .unwrap();
        assert!((end - 3.0).abs() < 1e-8, "{end}");
        let codegen = text.replace("simulate", "codegen");
        std::fs::write(&path, &codegen).unwrap();
        let mut wrong_task = request;
        wrong_task["expectedContent"] = serde_json::json!(codegen);
        let reply = dispatch(wrong_task).await.unwrap().unwrap();
        assert_eq!(reply["ok"], false, "{reply}");
        assert!(
            reply["error"].as_str().unwrap().contains("simulation task"),
            "{reply}"
        );
    });
}
