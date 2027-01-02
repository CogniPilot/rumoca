use super::*;

async fn lens_title(
    server: &ModelicaLanguageServer,
    file: &Path,
    model: &str,
    member: &str,
) -> Result<String> {
    let uri = Url::from_file_path(file).unwrap();
    let text = format!("model {model}\n  Lib.{member} a;\nend {model};\n");
    server
        .session
        .write()
        .await
        .update_document(&session_document_uri_key(&uri), &text);
    let lens = server
        .code_lens(CodeLensParams {
            text_document: TextDocumentIdentifier { uri },
            work_done_progress_params: Default::default(),
            partial_result_params: Default::default(),
        })
        .await?
        .expect("missing lenses")
        .into_iter()
        .next()
        .expect("missing model lens");
    Ok(server
        .code_lens_resolve(lens)
        .await?
        .command
        .expect("unresolved lens")
        .title)
}

fn library(root: &Path, dir: &str, member: &str) {
    let path = root.join(dir).join("Lib");
    std::fs::create_dir_all(&path).unwrap();
    std::fs::write(path.join("package.mo"), format!(
       "package Lib\n  model {member}\n    Real x;\n  equation\n    der(x)=1;\n  end {member};\nend Lib;"
    )).unwrap();
}

fn preset(root: &Path, name: &str, model: &str, dir: &str) {
    std::fs::write(root.join(format!("rumoca-scenario.{name}.toml")),
        format!("[rumoca]\nversion='1'\ntask='simulate'\n[model]\nname='{model}'\nfile='{model}.mo'\n[sim]\nsource_root_overrides=['{dir}/Lib']\n")).unwrap();
}

#[test]
fn one_preset_does_not_enable_a_sibling_or_a_different_document() {
    run_async_test(async {
        let root = new_temp_dir("lens-unique");
        library(&root, "v1", "A");
        preset(&root, "one", "Active", "v1");
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        for _ in 0..2 {
            let title = lens_title(server, &root.join("Active.mo"), "Active", "A")
                .await
                .unwrap();
            assert!(title.starts_with("Balanced"), "{title}");
            let other = lens_title(server, &root.join("Other.mo"), "Other", "A")
                .await
                .unwrap();
            assert!(other.contains("unresolved type reference"), "{other}");
        }
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        let wrong = lens_title(server, &root.join("Wrong.mo"), "Active", "A")
            .await
            .unwrap();
        assert!(wrong.contains("unresolved type reference"), "{wrong}");
    });
}

#[test]
fn two_versions_never_supply_each_others_lenses() {
    run_async_test(async {
        let root = new_temp_dir("lens-independent");
        library(&root, "v1", "A");
        library(&root, "v2", "B");
        preset(&root, "one", "First", "v1");
        preset(&root, "two", "Second", "v2");
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        server.reload_scenario_config().await;
        for (model, member, valid) in [
            ("First", "A", true),
            ("Second", "B", true),
            ("First", "B", false),
            ("Second", "A", false),
            ("Second", "B", true),
            ("First", "A", true),
        ] {
            let title = lens_title(server, &root.join(format!("{model}.mo")), model, member)
                .await
                .unwrap();
            if valid {
                assert!(title.starts_with("Balanced"), "{title}");
            } else {
                assert!(title.contains("unresolved type reference"), "{title}");
            }
        }
        assert!(
            server
                .session
                .read()
                .await
                .loaded_source_root_path_keys()
                .is_empty()
        );
    });
}

#[test]
fn preset_edits_do_not_retain_a_previous_library_or_pick_an_ambiguous_profile() {
    run_async_test(async {
        let root = new_temp_dir("lens-preset-edit");
        library(&root, "v1", "A");
        library(&root, "v2", "B");
        let file = root.join("Active.mo");
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        preset(&root, "one", "Active", "v1");
        let before = lens_title(server, &file, "Active", "A").await.unwrap();
        assert!(before.starts_with("Balanced"), "{before}");
        preset(&root, "one", "Active", "v2");
        server.reload_scenario_config().await;
        let old = lens_title(server, &file, "Active", "A").await.unwrap();
        assert!(old.contains("unresolved type reference"), "{old}");
        let current = lens_title(server, &file, "Active", "B").await.unwrap();
        assert!(current.starts_with("Balanced"), "{current}");
        preset(&root, "two", "Active", "v1");
        server.reload_scenario_config().await;
        let ambiguous = lens_title(server, &file, "Active", "B").await.unwrap_err();
        assert!(
            ambiguous.message.contains("ambiguous scenario"),
            "{ambiguous}"
        );
    });
}

#[test]
fn lens_roots_keep_workspace_profile_host_order_and_live_document_text() {
    run_async_test(async {
        let root = new_temp_dir("lens-root-order");
        library(&root, "profile", "A");
        let global = write_test_source_root(&root, "Global");
        let host = write_test_source_root(&root, "Host");
        std::fs::write(
            root.join("rumoca-workspace.toml"),
            "source_roots = ['Global']\n",
        )
        .unwrap();
        preset(&root, "one", "Active", "profile");
        let file = root.join("Active.mo");
        let uri = Url::from_file_path(&file).unwrap();
        let service = new_test_service();
        let server = service.inner();
        *server.workspace_root.write().await = Some(root.clone());
        *server.initial_source_root_paths.write().await = vec![host.to_string_lossy().to_string()];
        server.reload_scenario_config().await;
        let title = lens_title(server, &file, "Active", "A").await.unwrap();
        assert!(title.starts_with("Balanced"), "{title}");
        let view = server
            .source_view_for_request(&uri, Some("Active"))
            .await
            .unwrap()
            .unwrap();
        let selected = view.source_root_paths.read().await;
        let actual = selected
            .iter()
            .map(|root| canonical_path_key(root))
            .collect::<Vec<_>>();
        let expected = [global, root.join("profile/Lib"), host]
            .map(|path| canonical_path_key(&path.to_string_lossy()));
        assert_eq!(actual, expected);
    });
}
