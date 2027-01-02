use super::*;

fn assert_multi_source_root_namespace_timing(
    cold: &LoggedCompletionTimingSummary,
    warm: &LoggedCompletionTimingSummary,
) {
    assert_eq!(cold.requested_edit_epoch, warm.requested_edit_epoch);
    assert!(!cold.request_was_stale);
    assert!(!warm.request_was_stale);
    assert_eq!(cold.semantic_layer, "package_def_map");
    assert_eq!(warm.semantic_layer, "package_def_map");
}

#[test]
fn completion_warm_namespace_cache_reuse_with_multiple_source_root_paths() {
    let _guard = session_stats_test_guard();
    let temp = new_temp_dir("multi-source-root-completion-timing");
    let timing_path = temp.join("completion-timings.jsonl");

    run_async_test(async {
        reset_session_cache_stats();
        let lib_path = write_test_source_root(&temp, "Lib");
        let aux_path = write_test_source_root(&temp, "Aux");
        let extra_path = write_test_source_root(&temp, "Extra");
        let lib_key = canonical_path_key(lib_path.to_string_lossy().as_ref());
        let aux_key = canonical_path_key(aux_path.to_string_lossy().as_ref());
        let extra_key = canonical_path_key(extra_path.to_string_lossy().as_ref());
        let active_path = temp.join("active.mo");
        let active_uri = Url::from_file_path(&active_path).expect("file uri");
        let active_key = session_document_uri_key(&active_uri);
        let active_source = "model Active\n  Lib.\nend Active;\n";

        let service = new_test_service();
        let server = service.inner();
        *server.completion_timing_path.write().await = Some(timing_path.clone());
        *server.source_root_paths.write().await = vec![
            lib_path.to_string_lossy().to_string(),
            aux_path.to_string_lossy().to_string(),
            extra_path.to_string_lossy().to_string(),
        ];
        {
            let mut session = server.session.write().await;
            session.update_document(&active_key, active_source);
        }

        let request = || CompletionParams {
            text_document_position: TextDocumentPositionParams {
                text_document: TextDocumentIdentifier {
                    uri: active_uri.clone(),
                },
                position: Position {
                    line: 1,
                    character: "  Lib.".len() as u32,
                },
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
            context: None,
        };

        assert_completion_contains_label(server, request(), "A").await;
        {
            let loaded_source_roots = server.session.read().await.loaded_source_root_path_keys();
            assert!(
                loaded_source_roots.contains(&lib_key),
                "first completion should load the referenced source root"
            );
            assert!(
                loaded_source_roots.contains(&aux_key),
                "first completion should load sibling source roots in the same request"
            );
            assert!(
                loaded_source_roots.contains(&extra_key),
                "first completion should load every remaining sibling source root in the same request"
            );
        }
        assert_completion_contains_label(server, request(), "A").await;
    });

    let entries: Vec<LoggedCompletionTimingSummary> = read_jsonl(&timing_path);
    assert_eq!(
        entries.len(),
        2,
        "expected cold and warm completion timings"
    );
    assert_multi_source_root_namespace_timing(&entries[0], &entries[1]);
    assert!(
        entries[0]
            .session_cache_delta
            .namespace_completion_cache_misses
            >= 1,
        "cold namespace completion should miss the namespace completion cache"
    );
    assert!(
        entries[1]
            .session_cache_delta
            .namespace_completion_cache_hits
            >= 1,
        "warm namespace completion should hit the namespace completion cache"
    );
    assert_eq!(
        entries[1]
            .session_cache_delta
            .namespace_completion_cache_misses,
        0,
        "warm namespace completion should not miss after sibling roots are preloaded"
    );
}
