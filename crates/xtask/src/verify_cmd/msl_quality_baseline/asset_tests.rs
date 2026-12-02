//! Reading the promoted asset, with its fetch stood in for: what is kept,
//! what is refused, and where a run falls back.

use super::{
    AssetSource, MSL_QUALITY_BASELINE_ASSET_URL, MSL_QUALITY_BASELINE_FALLBACK_REL,
    download_promoted_asset, fetch_msl_quality_baseline_asset, fetch_over_http,
    promoted_baseline_or_offline_fallback, run_promoted_asset,
};
use crate::http_fetch::loopback::{BLOB_NOT_FOUND, Reply, serve};
use std::fs;
use std::path::Path;

const ASSET: &[u8] = br#"{"quality_gate_version": 15}"#;

/// A fetch that reads the asset at the promoted URL.
fn served(url: &str) -> Result<Vec<u8>, String> {
    assert_eq!(url, MSL_QUALITY_BASELINE_ASSET_URL);
    Ok(ASSET.to_vec())
}

/// A fetch that cannot reach the asset.
fn unreachable(_: &str) -> Result<Vec<u8>, String> {
    Err("failed to download latest promoted asset (offline)".to_string())
}

/// A fetch that reads something that is not JSON.
fn garbled(_: &str) -> Result<Vec<u8>, String> {
    Ok(b"<html>rate limited</html>".to_vec())
}

/// A copy an earlier run left where the asset is written.
fn stale_copy(root: &Path) -> std::path::PathBuf {
    let path = root.join("target/msl/baselines/msl_quality_baseline.json");
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(&path, "stale").unwrap();
    path
}

/// A read asset replaces any earlier copy, and only this run's asset is kept.
#[test]
fn a_read_asset_replaces_the_copy_an_earlier_run_left() {
    let root = tempfile::tempdir().unwrap();
    let stale = stale_copy(root.path());
    let written = fetch_msl_quality_baseline_asset(root.path(), served)
        .unwrap()
        .expect("the asset was read");
    assert_eq!(written, stale);
    assert_eq!(fs::read(&written).unwrap(), ASSET);
}

/// An asset that cannot be read leaves no copy behind, so an earlier run's is
/// never taken for this run's.
#[test]
fn an_unreadable_asset_leaves_no_copy_behind() {
    let root = tempfile::tempdir().unwrap();
    let stale = stale_copy(root.path());
    let why = fetch_msl_quality_baseline_asset(root.path(), unreachable)
        .unwrap()
        .expect_err("nothing was read");
    assert!(why.contains("offline"), "{why}");
    assert!(!stale.exists());
    assert!(
        fetch_msl_quality_baseline_asset(tempfile::tempdir().unwrap().path(), unreachable)
            .unwrap()
            .is_err()
    );
}

/// What was read must be JSON; anything else is an error, and nothing is kept.
#[test]
fn an_asset_that_is_not_json_is_refused() {
    let root = tempfile::tempdir().unwrap();
    let stale = stale_copy(root.path());
    let error = fetch_msl_quality_baseline_asset(root.path(), garbled)
        .unwrap_err()
        .to_string();
    assert!(error.contains("is not valid JSON"), "{error}");
    assert!(!stale.exists());
}

/// In CI a missing asset fails the run; offline it is allowed; a read asset
/// is returned either way.
#[test]
fn a_promoted_asset_is_required_in_ci_and_optional_offline() {
    let root = tempfile::tempdir().unwrap();
    let ci = |get| AssetSource {
        in_ci: true,
        get,
        pinned: None,
    };
    let offline = |get| AssetSource {
        in_ci: false,
        get,
        pinned: None,
    };
    let error = download_promoted_asset(root.path(), &ci(unreachable))
        .unwrap_err()
        .to_string();
    assert!(error.contains("CI never falls back"), "{error}");
    assert_eq!(
        download_promoted_asset(root.path(), &offline(unreachable)).unwrap(),
        None
    );
    let asset = download_promoted_asset(root.path(), &ci(served))
        .unwrap()
        .expect("the asset was read");
    assert_eq!(fs::read(asset).unwrap(), ASSET);
}

/// A re-measurement judges against the promoted asset, or, offline only, the
/// checked-in baseline; in CI there is no fallback.
#[test]
fn a_re_measurement_falls_back_to_the_checked_in_baseline_only_offline() {
    let root = tempfile::tempdir().unwrap();
    let offline = AssetSource {
        in_ci: false,
        get: unreachable,
        pinned: None,
    };
    assert_eq!(
        promoted_baseline_or_offline_fallback(root.path(), &offline).unwrap(),
        root.path().join(MSL_QUALITY_BASELINE_FALLBACK_REL)
    );
    let ci = AssetSource {
        in_ci: true,
        get: unreachable,
        pinned: None,
    };
    assert!(promoted_baseline_or_offline_fallback(root.path(), &ci).is_err());
    let promoted = AssetSource {
        in_ci: true,
        get: served,
        pinned: None,
    };
    assert_eq!(
        promoted_baseline_or_offline_fallback(root.path(), &promoted).unwrap(),
        root.path()
            .join("target/msl/baselines/msl_quality_baseline.json")
    );
}

/// The live source is CI exactly when `GITHUB_ACTIONS` is set.
#[test]
fn the_live_source_is_ci_exactly_under_github_actions() {
    assert_eq!(
        AssetSource::live().in_ci,
        std::env::var_os("GITHUB_ACTIONS").is_some()
    );
}

/// The live fetch follows the download rules: an asset its release storage
/// briefly does not find is read on the next try (#829 shard 3, and twice
/// before it, failed on this).
#[test]
fn the_live_fetch_reads_an_asset_storage_briefly_did_not_find() {
    let (url, count) = serve(vec![
        Reply::Response(404, BLOB_NOT_FOUND),
        Reply::Body(ASSET),
    ]);
    assert_eq!(fetch_over_http(&url).expect("second try"), ASSET);
    assert_eq!(count.load(std::sync::atomic::Ordering::SeqCst), 2);
}

/// A promotion's baseline is written where it is asked for.
#[test]
fn the_promoted_asset_command_writes_the_asset() {
    let root = tempfile::tempdir().unwrap();
    let out = root.path().join("ratchet/current-baseline.json");
    run_promoted_asset(root.path(), &out, served).expect("the asset was read");
    assert_eq!(fs::read(&out).unwrap(), ASSET);
}

/// A promotion never judges against another baseline: an asset that cannot
/// be read fails the command on any machine, names the asset and why, and
/// leaves nothing to read.
#[test]
fn the_promoted_asset_command_fails_without_the_asset_and_never_falls_back() {
    let root = tempfile::tempdir().unwrap();
    let out = root.path().join("ratchet/current-baseline.json");
    let error = format!(
        "{:#}",
        run_promoted_asset(root.path(), &out, unreachable).unwrap_err()
    );
    assert!(error.contains(MSL_QUALITY_BASELINE_ASSET_URL), "{error}");
    assert!(error.contains("offline"), "{error}");
    assert!(error.contains("never falls back"), "{error}");
    assert!(!out.exists());
}

/// A run that fetched the asset once reads that copy and never downloads:
/// `unreachable` would fail if it were called. A pinned copy that is not
/// JSON is refused.
#[test]
fn a_pinned_promoted_asset_is_read_instead_of_downloaded() {
    let root = tempfile::tempdir().unwrap();
    let pinned = root.path().join("pinned.json");
    fs::write(&pinned, ASSET).unwrap();
    let source = AssetSource {
        in_ci: true,
        get: unreachable,
        ..AssetSource::for_run(Some(&pinned))
    };
    assert_eq!(
        download_promoted_asset(root.path(), &source).unwrap(),
        Some(pinned.clone())
    );
    fs::write(&pinned, b"not json").unwrap();
    assert!(download_promoted_asset(root.path(), &source).is_err());
    // A run given no copy has none to read.
    assert_eq!(AssetSource::for_run(None).pinned, None);
}

/// CI fetches the run's one promoted asset in the workflow, before xtask is
/// built; it must fetch the asset xtask reads.
#[test]
fn the_workflow_fetches_the_promoted_asset_xtask_reads() {
    let workflow = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../.github/workflows/ci.yml");
    let workflow = fs::read_to_string(workflow).unwrap();
    assert!(workflow.contains(&format!("            {MSL_QUALITY_BASELINE_ASSET_URL}\n")));
}
