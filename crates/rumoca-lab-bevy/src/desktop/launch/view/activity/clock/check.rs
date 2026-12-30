//! Compare the staged browser observer with the native clock at twilight.
use super::super::Activity;
use super::*;
use flate2::read::GzDecoder;
use sha2::{Digest, Sha256};
use std::{fs, io::Read, path::Path, process::Command};

/// `tiles` is the native survey directory and `site` the matching web site.
/// Node joins a loopback publisher as a late observer.
pub(in crate::launch) fn check(tiles: &Path, site: &Path) -> Result<()> {
    let index = fs::read(tiles.join("tiles.json"))?;
    let terrain = format!("{:x}", Sha256::digest(&index));
    let map: serde_json::Value = serde_json::from_slice(&index)?;
    let file = map["activity"].as_str().ok_or("missing activity")?;
    let mut routes = fs::read(tiles.join(file))?;
    if file.ends_with(".gz") {
        let mut decoded = Vec::new();
        GzDecoder::new(routes.as_slice()).read_to_end(&mut decoded)?;
        routes = decoded;
    }
    let activity: Activity = serde_json::from_slice(&routes)?;
    let mut host = Host::bind("127.0.0.1:0".parse()?)?;
    let mut line = Timeline::default();
    let at = Instant::now();
    host.update(
        &mut line,
        &terrain,
        Some((at, 125.58093123735827)),
        0.013,
        at,
    );
    let address = format!("ws://{}/traffic", host.publisher.address());
    let output = Command::new("node")
        .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/traffic-observer.mjs"))
        .arg(address)
        .arg(terrain)
        .arg(site)
        .output()?;
    if !output.status.success() {
        return Err(String::from_utf8_lossy(&output.stderr).into());
    }
    let rows: Vec<(u32, bool, f64)> = serde_json::from_slice(&output.stdout)?;
    assert_eq!(rows.len(), activity.routes.len());
    let (time, sun) = line.sample(at).ok_or("no committed frame")?;
    let active = rows.iter().filter(|row| row.1).count();
    assert!(active > 0 && active < rows.len());
    let count = rows.len();
    for ((id, visible, station), r) in rows.into_iter().zip(activity.routes) {
        let progress = super::super::street_progress::project(
            time,
            r.speed,
            r.offset,
            r.points.last().unwrap()[3],
            sun,
            r.activity[0],
            r.activity[1],
            r.threshold,
        );
        assert_eq!((id, visible), (r.id, progress.active > 0.));
        assert!((station - progress.station).abs() < 1e-9, "route {id}");
    }
    println!("Twilight observer matched {active} active of {count} routes");
    Ok(())
}
