//! Reading the promoted asset, with its fetch stood in for: what is kept,
//! what is refused, and where a run falls back.

use super::{
    AssetSource, MSL_QUALITY_BASELINE_ASSET_URL, MSL_QUALITY_BASELINE_FALLBACK_REL,
    download_promoted_asset, fetch_msl_quality_baseline_asset,
    promoted_baseline_or_offline_fallback,
};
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
    assert_eq!(
        fetch_msl_quality_baseline_asset(root.path(), unreachable).unwrap(),
        None
    );
    assert!(!stale.exists());
    assert_eq!(
        fetch_msl_quality_baseline_asset(tempfile::tempdir().unwrap().path(), unreachable).unwrap(),
        None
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
    let ci = |get| AssetSource { in_ci: true, get };
    let offline = |get| AssetSource { in_ci: false, get };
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
    };
    assert_eq!(
        promoted_baseline_or_offline_fallback(root.path(), &offline).unwrap(),
        root.path().join(MSL_QUALITY_BASELINE_FALLBACK_REL)
    );
    let ci = AssetSource {
        in_ci: true,
        get: unreachable,
    };
    assert!(promoted_baseline_or_offline_fallback(root.path(), &ci).is_err());
    let promoted = AssetSource {
        in_ci: true,
        get: served,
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
