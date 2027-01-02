use super::*;
use rumoca_compile::codegen::targets::parse_target_manifest;

fn manifest_files(toml: &str) -> Vec<TargetFile> {
    parse_target_manifest(toml)
        .expect("manifest should parse")
        .files
}

fn fixture_manifest() -> rumoca_compile::codegen::targets::TargetManifest {
    parse_target_manifest(
        r#"
version = 1
ir = "dae"
reads = ["dae"]
name = "package-fixture"
readiness_level = 2

[capabilities]

[[assets]]
source = "fixture-assets"
dest = "assets/"

[[files]]
id = "marker"
path = "marker.txt"
template = "marker-template"
"#,
    )
    .expect("fixture manifest parses")
}

fn build_fixture(
    out_dir: &Path,
    archive_path: Option<&Path>,
    marker: &str,
    fail_render: bool,
    fail_assets: bool,
) -> Result<()> {
    let manifest = fixture_manifest();
    let package = PackageSpec {
        required_files: vec!["marker.txt".to_owned()],
        zip: archive_path.map(|path| ZipPackage {
            archive_path: path.to_owned(),
        }),
    };
    render_and_package(
        &manifest.files,
        |template, _| {
            if fail_render && template == "marker-template" {
                return Err(anyhow::anyhow!("injected render failure"));
            }
            Ok(if template == "marker-template" {
                marker.to_owned()
            } else {
                template.to_owned()
            })
        },
        &manifest.assets,
        |_| {
            if fail_assets {
                return Err(anyhow::anyhow!("injected asset failure"));
            }
            Ok(vec![TargetAssetFile {
                relative_path: "payload.bin".to_owned(),
                bytes: b"asset bytes".to_vec(),
            }])
        },
        &package,
        out_dir,
    )
    .map(drop)
}

fn output_snapshot(out_dir: &Path, archive_path: Option<&Path>) -> Vec<Vec<u8>> {
    let mut snapshot = vec![
        fs::read(out_dir.join("marker.txt")).expect("marker exists"),
        fs::read(out_dir.join("assets/payload.bin")).expect("asset exists"),
    ];
    if let Some(archive_path) = archive_path {
        snapshot.push(fs::read(archive_path).expect("archive exists"));
    }
    snapshot
}

#[test]
fn late_package_root_is_preserved_at_install() {
    let workspace = tempfile::tempdir().expect("workspace");
    let staged = tempfile::tempdir_in(workspace.path()).expect("staging directory");
    fs::write(staged.path().join("marker.txt"), b"new marker").expect("stage marker");
    let root = workspace.path().join("product");
    crate::compile_products::require_target_destination_absent(workspace.path(), &root)
        .expect("vacant at preflight");
    fs::create_dir(&root).expect("late empty destination");

    let error = install_staged_package(&staged, &root, None)
        .expect_err("an empty directory that arrived late still belongs to another writer");
    assert!(
        error
            .to_string()
            .contains("Install staged compiler product")
    );
    assert_eq!(fs::read_dir(&root).unwrap().count(), 0);
    assert_eq!(
        fs::read(staged.path().join("marker.txt")).unwrap(),
        b"new marker"
    );
}

#[test]
fn late_package_archive_is_preserved_and_the_new_root_is_rolled_back() {
    let workspace = tempfile::tempdir().expect("workspace");
    let staged = tempfile::tempdir_in(workspace.path()).expect("staging directory");
    fs::write(staged.path().join("marker.txt"), b"new marker").expect("stage marker");
    let root = workspace.path().join("product");
    let archive = workspace.path().join("product.zip");
    crate::compile_products::require_target_destination_absent(workspace.path(), &archive)
        .expect("archive vacant at preflight");
    let staged_archive = stage_archive(staged.path(), &archive).expect("build staged archive");
    fs::write(&archive, b"other writer's archive").expect("late archive");

    let error = install_staged_package(&staged, &root, Some((&staged_archive, &archive)))
        .expect_err("archive destination occupied after staging");
    assert!(error.to_string().contains("product.zip"), "{error:#}");
    assert_eq!(fs::read(&archive).unwrap(), b"other writer's archive");
    assert!(
        !root.exists(),
        "the package installed by this attempt must be rolled back"
    );
}

/// A multi-level checksum web is ordered producer-first, with the catalog
/// emitted only after every index it references.
#[test]
fn topo_sort_orders_producers_before_consumers() {
    let files = manifest_files(
        r#"
version = 1
ir = "dae"
reads = ["dae"]
name = "web"
readiness_level = 2

[capabilities]

[[files]]
id = "source_data"
path = "data/source.bin"
template = "source.jinja"

[[files]]
id = "api"
path = "include/api.txt"
template = "api.jinja"

[[files]]
id = "implementation"
path = "lib/implementation.txt"
template = "implementation.jinja"

[[files]]
id = "data_index"
path = "indexes/data.txt"
template = "data-index.jinja"
  [[files.checksums]]
  of = "source_data"
  algorithm = "sha1"
  as = "source_sha1"

[[files]]
id = "library_index"
path = "indexes/library.txt"
template = "library-index.jinja"
  [[files.checksums]]
  of = "data_index"
  algorithm = "sha1"
  as = "data_index_sha1"
  [[files.checksums]]
  of = "api"
  algorithm = "sha1"
  as = "api_sha1"
  [[files.checksums]]
  of = "implementation"
  algorithm = "sha1"
  as = "implementation_sha1"

[[files]]
id = "catalog"
path = "catalog.txt"
template = "catalog.jinja"
  [[files.checksums]]
  of = "data_index"
  algorithm = "sha1"
  as = "data_index_sha1"
  [[files.checksums]]
  of = "library_index"
  algorithm = "sha1"
  as = "library_index_sha1"
"#,
    );
    let order = topo_sort(&files).expect("DAG should topo-sort");
    let position: HashMap<&str, usize> = order
        .iter()
        .enumerate()
        .map(|(rank, &index)| (files[index].id.as_deref().unwrap(), rank))
        .collect();
    assert!(position["source_data"] < position["data_index"]);
    assert!(position["data_index"] < position["library_index"]);
    assert!(position["api"] < position["library_index"]);
    assert!(position["implementation"] < position["library_index"]);
    assert!(position["data_index"] < position["catalog"]);
    assert!(position["library_index"] < position["catalog"]);
    assert_eq!(position["catalog"], files.len() - 1);
}

/// A mutual A<->B cycle renders nothing (parse allows it — both ids exist,
/// no self edge — so the topo sort is the guard).
#[test]
fn topo_sort_rejects_a_cycle() {
    let files = manifest_files(
        r#"
version = 1
ir = "dae"
reads = ["dae"]
name = "cycle"
readiness_level = 2

[capabilities]

[[files]]
id = "a"
path = "a.xml"
template = "a.jinja"
  [[files.checksums]]
  of = "b"
  algorithm = "sha1"
  as = "b_sha1"

[[files]]
id = "b"
path = "b.xml"
template = "b.jinja"
  [[files.checksums]]
  of = "a"
  algorithm = "sha1"
  as = "a_sha1"
"#,
    );
    let err = topo_sort(&files).expect_err("a mutual cycle must render nothing");
    assert!(err.to_string().contains("cycle"), "{err}");
}

/// A self-hash edge is rejected at parse time (no file can embed its own
/// hash — the DAG-by-construction invariant).
#[test]
fn self_hash_edge_is_rejected_at_parse() {
    let err = parse_target_manifest(
        r#"
version = 1
ir = "dae"
reads = ["dae"]
name = "self"
readiness_level = 2

[capabilities]

[[files]]
id = "m"
path = "m.xml"
template = "m.jinja"
  [[files.checksums]]
  of = "m"
  algorithm = "sha1"
  as = "m_sha1"
"#,
    )
    .expect_err("a self-hash edge must be refused");
    assert!(err.to_string().contains("checksums itself"), "{err}");
}

/// A checksum `of` naming no declared id is rejected at parse time.
#[test]
fn dangling_checksum_of_is_rejected_at_parse() {
    let err = parse_target_manifest(
        r#"
version = 1
ir = "dae"
reads = ["dae"]
name = "dangling"
readiness_level = 2

[capabilities]

[[files]]
id = "c"
path = "c.xml"
template = "c.jinja"
  [[files.checksums]]
  of = "missing"
  algorithm = "sha1"
  as = "missing_sha1"
"#,
    )
    .expect_err("a dangling checksum `of` must be refused");
    assert!(err.to_string().contains("names no [[files]] id"), "{err}");
}

/// End-to-end: render in dependency order, inject each producer's real
/// SHA-1 downstream under its `as` key, and write the exact hashed bytes.
/// The consumer's rendered content carries the SHA-1 of the producer's
/// on-disk bytes — the no-placeholder guarantee, black-box.
#[test]
fn render_and_package_threads_real_producer_hashes() {
    let files = manifest_files(
        r#"
version = 1
ir = "dae"
reads = ["dae"]
name = "e2e"
readiness_level = 2

[capabilities]

[[assets]]
source = "fake-assets"
dest = "schemas/"

[[files]]
id = "leaf"
path = "leaf.txt"
template = "leaf-template"

[[files]]
id = "root"
path = "root.txt"
template = "root-template"
  [[files.checksums]]
  of = "leaf"
  algorithm = "sha1"
  as = "leaf_sha1"
"#,
    );
    // Fake renderer: `leaf-template` -> fixed content; `root-template` ->
    // text embedding the injected `leaf_sha1`; path templates -> the path.
    let render = |template: &str, artifact: &ArtifactRenderContext<'_>| -> Result<String> {
        Ok(match template {
            "leaf-template" => "LEAF-BODY".to_string(),
            "root-template" => format!(
                "root sees leaf={}",
                artifact
                    .checksums
                    .get("leaf_sha1")
                    .expect("leaf_sha1 injected")
            ),
            other => other.to_string(), // path templates render to themselves
        })
    };
    let asset_source = |bundle: &AssetBundle| -> Result<Vec<TargetAssetFile>> {
        assert_eq!(bundle.source, "fake-assets");
        assert_eq!(bundle.shared_from, None);
        Ok(vec![TargetAssetFile {
            relative_path: "LICENSE".to_string(),
            bytes: b"license bytes".to_vec(),
        }])
    };
    let dir = tempfile::tempdir().expect("temp dir");
    let out_dir = dir.path().join("product");
    let package = PackageSpec {
        required_files: vec!["root.txt".to_string()],
        zip: None,
    };
    let manifest = parse_target_manifest(
        r#"
version = 1
ir = "dae"
reads = ["dae"]
name = "e2e"
readiness_level = 2

[capabilities]

[[assets]]
source = "fake-assets"
dest = "schemas/"

[[files]]
id = "leaf"
path = "leaf.txt"
template = "leaf-template"

[[files]]
id = "root"
path = "root.txt"
template = "root-template"
  [[files.checksums]]
  of = "leaf"
  algorithm = "sha1"
  as = "leaf_sha1"
"#,
    )
    .expect("manifest parses");

    render_and_package(
        &files,
        render,
        &manifest.assets,
        asset_source,
        &package,
        &out_dir,
    )
    .expect("declarative package build should succeed");

    let leaf_bytes = std::fs::read(out_dir.join("leaf.txt")).expect("leaf written");
    let expected = sha1_hex(&leaf_bytes);
    let root = std::fs::read_to_string(out_dir.join("root.txt")).expect("root written");
    assert_eq!(root, format!("root sees leaf={expected}"));
    let license = std::fs::read_to_string(out_dir.join("schemas/LICENSE")).expect("asset copied");
    assert_eq!(license, "license bytes");
}

#[test]
fn render_failure_preserves_previous_directory_and_archive() {
    let temp = tempfile::tempdir().expect("temp dir");
    let out_dir = temp.path().join("product");
    let archive = temp.path().join("product.zip");
    build_fixture(&out_dir, Some(&archive), "old marker", false, false)
        .expect("initial package succeeds");
    let before = output_snapshot(&out_dir, Some(&archive));

    let error = build_fixture(&out_dir, Some(&archive), "new marker", true, false)
        .expect_err("render failure must abort replacement");

    assert!(
        error.to_string().contains("Render target template"),
        "{error}"
    );
    assert_eq!(output_snapshot(&out_dir, Some(&archive)), before);
}

#[test]
fn asset_resolution_failure_preserves_previous_directory_and_archive() {
    let temp = tempfile::tempdir().expect("temp dir");
    let out_dir = temp.path().join("product");
    let archive = temp.path().join("product.zip");
    build_fixture(&out_dir, Some(&archive), "old marker", false, false)
        .expect("initial package succeeds");
    let before = output_snapshot(&out_dir, Some(&archive));

    let error = build_fixture(&out_dir, Some(&archive), "new marker", false, true)
        .expect_err("asset failure must abort replacement");

    assert!(
        error.to_string().contains("Resolve target asset source"),
        "{error}"
    );
    assert_eq!(output_snapshot(&out_dir, Some(&archive)), before);
}

#[test]
fn missing_required_marker_preserves_previous_directory_and_archive() {
    let temp = tempfile::tempdir().expect("temp dir");
    let out_dir = temp.path().join("product");
    let archive = temp.path().join("product.zip");
    build_fixture(&out_dir, Some(&archive), "old marker", false, false)
        .expect("initial package succeeds");
    let before = output_snapshot(&out_dir, Some(&archive));
    let manifest = fixture_manifest();
    let package = PackageSpec {
        required_files: vec!["missing.txt".to_owned()],
        zip: Some(ZipPackage {
            archive_path: archive.clone(),
        }),
    };

    let error = render_and_package(
        &manifest.files,
        |template, _| {
            Ok(if template == "marker-template" {
                "new marker".to_owned()
            } else {
                template.to_owned()
            })
        },
        &manifest.assets,
        |_| {
            Ok(vec![TargetAssetFile {
                relative_path: "payload.bin".to_owned(),
                bytes: b"new asset bytes".to_vec(),
            }])
        },
        &package,
        &out_dir,
    )
    .expect_err("missing required marker must abort replacement");

    assert!(error.to_string().contains("is not produced"), "{error}");
    assert_eq!(output_snapshot(&out_dir, Some(&archive)), before);
}

#[test]
fn invalid_roots_are_rejected_before_render_or_asset_resolution() {
    use std::cell::Cell;

    let temp = tempfile::tempdir().expect("temp dir");
    let prior_root = temp.path().join("prior");
    build_fixture(&prior_root, None, "old marker", false, false).expect("initial package succeeds");
    let before = output_snapshot(&prior_root, None);
    let manifest = fixture_manifest();
    let package = PackageSpec {
        required_files: vec!["marker.txt".to_owned()],
        zip: None,
    };
    for invalid in [PathBuf::new(), PathBuf::from("."), prior_root.join("..")] {
        let render_calls = Cell::new(0);
        let asset_calls = Cell::new(0);
        let error = render_and_package(
            &manifest.files,
            |template, _| {
                render_calls.set(render_calls.get() + 1);
                Ok(template.to_owned())
            },
            &manifest.assets,
            |_| {
                asset_calls.set(asset_calls.get() + 1);
                Ok(Vec::new())
            },
            &package,
            &invalid,
        )
        .expect_err("invalid root must fail");
        assert!(
            error.to_string().contains("Package root"),
            "{invalid:?}: {error}"
        );
        assert_eq!(render_calls.get(), 0);
        assert_eq!(asset_calls.get(), 0);
        assert_eq!(output_snapshot(&prior_root, None), before);
    }
}

#[test]
fn occupied_archive_preserves_its_bytes_and_refuses_the_new_directory() {
    let temp = tempfile::tempdir().expect("temp dir");
    let out_dir = temp.path().join("product");
    let archive = temp.path().join("foreign.zip");
    fs::write(&archive, b"not a package archive").expect("foreign archive written");
    let before_archive = fs::read(&archive).expect("foreign archive readable");

    let error = build_fixture(&out_dir, Some(&archive), "new marker", false, false)
        .expect_err("foreign archive must not be replaced");

    assert!(error.to_string().contains("foreign.zip"), "{error}");
    assert!(!out_dir.exists());
    assert_eq!(
        fs::read(&archive).expect("archive survives"),
        before_archive
    );
}

#[cfg(unix)]
#[test]
fn archive_staging_failure_preserves_previous_directory_and_archive() {
    use std::os::unix::fs::PermissionsExt as _;

    let temp = tempfile::tempdir().expect("temp dir");
    let product_parent = temp.path().join("products");
    let archive_parent = temp.path().join("archives");
    fs::create_dir_all(&product_parent).expect("product parent");
    fs::create_dir_all(&archive_parent).expect("archive parent");
    let out_dir = product_parent.join("product");
    let archive = archive_parent.join("product.zip");
    build_fixture(&out_dir, Some(&archive), "old marker", false, false)
        .expect("initial package succeeds");
    let before = output_snapshot(&out_dir, Some(&archive));
    let original_mode = fs::metadata(&archive_parent)
        .expect("archive parent metadata")
        .permissions()
        .mode();
    fs::set_permissions(&archive_parent, fs::Permissions::from_mode(0o555))
        .expect("make archive parent read-only");

    let result = build_fixture(&out_dir, Some(&archive), "new marker", false, false);

    fs::set_permissions(&archive_parent, fs::Permissions::from_mode(original_mode))
        .expect("restore archive parent permissions");
    let error = result.expect_err("archive staging must fail in a read-only parent");
    assert!(
        error
            .to_string()
            .contains("Create archive staging directory"),
        "{error}"
    );
    assert_eq!(output_snapshot(&out_dir, Some(&archive)), before);
}

#[test]
fn publication_records_the_stage_before_a_user_adds_files() {
    let workspace = tempfile::tempdir().expect("workspace");
    let staged = tempfile::tempdir_in(workspace.path()).expect("staging directory");
    fs::write(staged.path().join("marker.txt"), b"new marker").expect("stage marker");
    let root = workspace.path().join("product");
    let archive = workspace.path().join("product.zip");
    let staged_archive = stage_archive(staged.path(), &archive).expect("build staged archive");

    let published = install_staged_package(&staged, &root, Some((&staged_archive, &archive)))
        .expect("publish staged package");
    assert_eq!(
        published.paths().map(Path::to_owned).collect::<Vec<_>>(),
        [
            root.canonicalize().unwrap(),
            archive.canonicalize().unwrap()
        ]
    );
    let notes = root.join("notes.txt");
    fs::write(&notes, b"user notes").expect("file that arrives after publishing");
    discard_products(&published.products).expect_err("edited directory is a foreign product");
    assert_eq!(fs::read(&notes).unwrap(), b"user notes");
    assert!(
        !archive.exists(),
        "the unchanged archive remains a recognized product"
    );
}

#[test]
fn deterministic_archive_contains_exact_staged_bytes() {
    use std::io::Read as _;

    let temp = tempfile::tempdir().expect("temp dir");
    let first_root = temp.path().join("first");
    let second_root = temp.path().join("second");
    let first_archive = temp.path().join("first.zip");
    let second_archive = temp.path().join("second.zip");
    build_fixture(
        &first_root,
        Some(&first_archive),
        "fixed marker",
        false,
        false,
    )
    .expect("first package succeeds");
    build_fixture(
        &second_root,
        Some(&second_archive),
        "fixed marker",
        false,
        false,
    )
    .expect("second package succeeds");

    assert_eq!(
        fs::read(&first_archive).expect("first archive"),
        fs::read(&second_archive).expect("second archive")
    );
    let file = fs::File::open(&first_archive).expect("archive opens");
    let mut archive = zip::ZipArchive::new(file).expect("archive parses");
    let mut marker = Vec::new();
    archive
        .by_name("marker.txt")
        .expect("marker entry")
        .read_to_end(&mut marker)
        .expect("marker bytes");
    assert_eq!(marker, fs::read(first_root.join("marker.txt")).unwrap());
    let mut asset = Vec::new();
    archive
        .by_name("assets/payload.bin")
        .expect("asset entry")
        .read_to_end(&mut asset)
        .expect("asset bytes");
    assert_eq!(
        asset,
        fs::read(first_root.join("assets/payload.bin")).unwrap()
    );
}

#[test]
fn late_companion_collision_preserves_foreign_file_and_rolls_back_package() {
    let temp = tempfile::tempdir().unwrap();
    let root = temp.path().join("package");
    let archive = temp.path().join("package.zip");
    let evidence = temp.path().join("evidence.json");
    let package = PackageSpec {
        required_files: vec!["marker.txt".to_owned()],
        zip: Some(ZipPackage {
            archive_path: archive.clone(),
        }),
    };
    let pending = Companion {
        destination: &evidence,
        encode: Box::new(|files, staged| {
            assert_eq!(files[Path::new("marker.txt")], b"marker-template");
            assert!(staged.metadata()?.len() > 0);
            fs::write(&evidence, b"foreign")?;
            Ok(b"new evidence".to_vec())
        }),
    };
    let result = render_and_package_with_companion(
        &fixture_manifest().files,
        |source, _| Ok(source.to_owned()),
        &[],
        |_| unreachable!(),
        &package,
        &root,
        Some(pending),
    );
    assert!(result.is_err());
    assert_eq!(fs::read(evidence).unwrap(), b"foreign");
    assert!(!root.exists());
    assert!(!archive.exists());
}
