use super::*;

#[test]
fn workspace_document_mutations_do_not_reschedule_source_root_read_prewarm() {
    run_async_test(async {
        let workspace_root = new_temp_dir("workspace-no-namespace-prewarm");
        let source_root_dir = write_test_source_root(&workspace_root, "InitLib");
        let workspace_uri = Url::from_directory_path(&workspace_root).expect("workspace uri");
        let service = new_test_service();
        let server = service.inner();

        server
            .initialize(InitializeParams {
                root_uri: Some(workspace_uri),
                initialization_options: Some(serde_json::json!({
                    "sourceRootPaths": [source_root_dir.to_string_lossy().to_string()]
                })),
                ..InitializeParams::default()
            })
            .await
            .expect("initialize should succeed");
        server.wait_for_source_root_read_prewarm_if_pending().await;
        let current_revision = server.current_analysis_revision().await;
        assert!(
            !server
                .session
                .read()
                .await
                .source_root_read_prewarm_is_pending(current_revision),
            "startup durable-root prewarm should finish before the workspace edit probe"
        );

        let document_path = workspace_root.join("active.mo");
        let document_uri = Url::from_file_path(&document_path).expect("file uri");
        server
            .did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem {
                    uri: document_uri.clone(),
                    language_id: "modelica".to_string(),
                    version: 1,
                    text: "model First\nend First;\n".to_string(),
                },
            })
            .await;
        let current_revision = server.current_analysis_revision().await;
        assert!(
            !server
                .session
                .read()
                .await
                .source_root_read_prewarm_is_pending(current_revision),
            "workspace did_open should not reschedule durable source-root read prewarm"
        );

        server
            .did_change(DidChangeTextDocumentParams {
                text_document: VersionedTextDocumentIdentifier {
                    uri: document_uri.clone(),
                    version: 2,
                },
                content_changes: vec![TextDocumentContentChangeEvent {
                    range: None,
                    range_length: None,
                    text: "model Second\nend Second;\n".to_string(),
                }],
            })
            .await;
        let current_revision = server.current_analysis_revision().await;
        assert!(
            !server
                .session
                .read()
                .await
                .source_root_read_prewarm_is_pending(current_revision),
            "workspace did_change should not reschedule durable source-root read prewarm"
        );

        server
            .did_close(DidCloseTextDocumentParams {
                text_document: TextDocumentIdentifier { uri: document_uri },
            })
            .await;
        let current_revision = server.current_analysis_revision().await;
        assert!(
            !server
                .session
                .read()
                .await
                .source_root_read_prewarm_is_pending(current_revision),
            "workspace did_close should not reschedule durable source-root read prewarm"
        );
    });
}

#[test]
fn workspace_did_change_does_not_wait_for_pending_source_root_read_prewarm() {
    run_async_test(async {
        let workspace_root = new_temp_dir("workspace-no-prewarm-wait");
        let document_path = workspace_root.join("active.mo");
        let document_uri = Url::from_file_path(&document_path).expect("file uri");
        let service = new_test_service();
        let server = service.inner();

        server
            .did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem {
                    uri: document_uri.clone(),
                    language_id: "modelica".to_string(),
                    version: 1,
                    text: "model First\nend First;\n".to_string(),
                },
            })
            .await;

        let session_revision = server.current_analysis_revision().await;
        server
            .session
            .write()
            .await
            .begin_source_root_read_prewarm(session_revision);

        let changed = tokio::time::timeout(
            std::time::Duration::from_millis(50),
            server.did_change(DidChangeTextDocumentParams {
                text_document: VersionedTextDocumentIdentifier {
                    uri: document_uri,
                    version: 2,
                },
                content_changes: vec![TextDocumentContentChangeEvent {
                    range: None,
                    range_length: None,
                    text: "model Second\nend Second;\n".to_string(),
                }],
            }),
        )
        .await;
        assert!(
            changed.is_ok(),
            "workspace did_change should not wait for unrelated source-root read prewarm"
        );
    });
}

#[test]
fn opening_loaded_source_root_document_does_not_leave_source_root_read_prewarm_pending() {
    run_async_test(async {
        let workspace_root = new_temp_dir("source-root-open-no-namespace-prewarm");
        let source_root_dir = write_test_source_root(&workspace_root, "InitLib");
        let workspace_uri = Url::from_directory_path(&workspace_root).expect("workspace uri");
        let service = new_test_service();
        let server = service.inner();

        server
            .initialize(InitializeParams {
                root_uri: Some(workspace_uri),
                initialization_options: Some(serde_json::json!({
                    "sourceRootPaths": [source_root_dir.to_string_lossy().to_string()]
                })),
                ..InitializeParams::default()
            })
            .await
            .expect("initialize should succeed");
        server.wait_for_source_root_read_prewarm_if_pending().await;
        let current_revision = server.current_analysis_revision().await;
        assert!(
            !server
                .session
                .read()
                .await
                .source_root_read_prewarm_is_pending(current_revision),
            "startup durable-root prewarm should finish before opening the source-root document"
        );

        let source_root_document_path = source_root_dir.join("package.mo");
        let source_root_document_uri =
            Url::from_file_path(&source_root_document_path).expect("file uri");
        let source_root_source = std::fs::read_to_string(&source_root_document_path)
            .expect("read cached source-root source");
        server
            .did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem {
                    uri: source_root_document_uri,
                    language_id: "modelica".to_string(),
                    version: 1,
                    text: source_root_source,
                },
            })
            .await;
        let current_revision = server.current_analysis_revision().await;
        assert!(
            !server
                .session
                .read()
                .await
                .source_root_read_prewarm_is_pending(current_revision),
            "opening a loaded source-root document with current text should finish any rescheduled source-root read prewarm before did_open returns"
        );
    });
}

#[test]
fn first_workspace_open_preserves_in_flight_namespace_prewarm() {
    let _guard = session_stats_test_guard();
    run_async_test(async {
        let workspace = new_temp_dir("in-flight-namespace");
        let lib = write_test_source_root(&workspace, "Lib");
        let service = new_test_service();
        let server = service.inner();
        server
            .initialize(InitializeParams {
                root_uri: Some(Url::from_directory_path(&workspace).unwrap()),
                initialization_options: Some(serde_json::json!({"sourceRootPaths": [lib]})),
                ..InitializeParams::default()
            })
            .await
            .unwrap();

        // The current-thread runtime has queued the startup worker. Open before it runs,
        // as a client can do immediately after receiving the initialize response.
        let uri = Url::from_file_path(workspace.join("Active.mo")).unwrap();
        server
            .did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem::new(
                    uri.clone(),
                    "modelica".into(),
                    1,
                    "model Active\n Lib.A item;\nend Active;\n".into(),
                ),
            })
            .await;
        let before = session_cache_stats();
        let result = server
            .completion(CompletionParams {
                text_document_position: TextDocumentPositionParams::new(
                    TextDocumentIdentifier::new(uri),
                    Position::new(1, 5),
                ),
                work_done_progress_params: WorkDoneProgressParams::default(),
                partial_result_params: PartialResultParams::default(),
                context: None,
            })
            .await
            .unwrap();
        let Some(CompletionResponse::Array(items)) = result else {
            panic!("expected namespace completion");
        };
        assert!(items.iter().any(|item| item.label == "A"));
        let delta = session_cache_stats().delta_since(before);
        assert_eq!(delta.namespace_completion_cache_misses, 0);
        assert!(delta.namespace_completion_cache_hits > 0);
    });
}

#[test]
fn pending_open_does_not_overwrite_a_newer_edit_or_reopen_a_closed_document() {
    run_async_test(async {
        let workspace = new_temp_dir("overtaken-open");
        let uri = Url::from_file_path(workspace.join("Active.mo")).unwrap();
        let key = session_document_uri_key(&uri);
        for close in [false, true] {
            let service = new_test_service();
            let server = service.inner();
            let revision = server.current_analysis_revision().await;
            server
                .session
                .write()
                .await
                .begin_source_root_read_prewarm(revision);
            let open = server.did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem::new(
                    uri.clone(),
                    "modelica".into(),
                    1,
                    "model Old end Old;".into(),
                ),
            });
            tokio::pin!(open);
            assert!(futures_util::poll!(open.as_mut()).is_pending());

            let fresh = "model Fresh end Fresh;";
            if close {
                server
                    .did_close(DidCloseTextDocumentParams {
                        text_document: TextDocumentIdentifier::new(uri.clone()),
                    })
                    .await;
            } else {
                server
                    .did_change(DidChangeTextDocumentParams {
                        text_document: VersionedTextDocumentIdentifier::new(uri.clone(), 2),
                        content_changes: vec![TextDocumentContentChangeEvent {
                            range: None,
                            range_length: None,
                            text: fresh.into(),
                        }],
                    })
                    .await;
            }
            server.finish_source_root_read_prewarm(revision).await;
            open.await;
            let document = server.document_snapshot(&key).await;
            assert_eq!(
                document.as_ref().map(|doc| doc.content.as_ref()),
                (!close).then_some(fresh)
            );
        }
    });
}

#[test]
fn pending_open_cannot_replace_a_reopened_document_at_the_same_version() {
    run_async_test(async {
        let service = new_test_service();
        let server = service.inner();
        let path = new_temp_dir("reopen-during-prewarm").join("Active.mo");
        let uri = Url::from_file_path(path).unwrap();
        let open = |text: &str| {
            server.did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem::new(
                    uri.clone(),
                    "modelica".into(),
                    1,
                    text.into(),
                ),
            })
        };
        let revision = server.current_analysis_revision().await;
        server
            .session
            .write()
            .await
            .begin_source_root_read_prewarm(revision);
        let old = open("model Old end Old;");
        tokio::pin!(old);
        assert!(futures_util::poll!(old.as_mut()).is_pending());
        server
            .did_close(DidCloseTextDocumentParams {
                text_document: TextDocumentIdentifier::new(uri.clone()),
            })
            .await;
        server.finish_source_root_read_prewarm(revision).await;
        let fresh = "model Fresh end Fresh;";
        open(fresh).await;
        old.await;
        let document = server
            .document_snapshot(&session_document_uri_key(&uri))
            .await;
        assert_eq!(document.unwrap().content.as_ref(), fresh);
    });
}
