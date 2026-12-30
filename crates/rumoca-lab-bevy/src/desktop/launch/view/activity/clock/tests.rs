use super::super::Activity;
use super::*;
use std::{path::Path, time::Duration};

fn packet(generation: u64, tick: u64, seconds: f64, sun_up: f64) -> Packet {
    Packet {
        version: 1,
        terrain_id: "ab".repeat(32),
        rules: RULES.into(),
        generation,
        tick,
        seconds,
        sun_up,
    }
}

#[test]
fn late_join_pause_and_new_epoch_interpolate_only_committed_frames() {
    let mut line = Timeline::default();
    let at = Instant::now();
    assert_eq!(line.sample(at), None);
    line.push(packet(7, 104, 83.5, -0.1), at);
    assert_eq!(line.sample(at), Some((83.5, -0.1)));
    line.push(packet(7, 105, 83.55, 0.1), at);
    let half = at + Duration::from_millis(25);
    assert_eq!(line.sample(half), Some((83.525, 0.)));
    let paused = at + Duration::from_secs(300);
    assert_eq!(line.sample(paused), Some((83.55, 0.1)));
    line.push(packet(8, 1, 0., 0.75), paused);
    assert_eq!(line.sample(paused), Some((0., 0.75)));
}

#[test]
fn skipped_ticks_cannot_rewind_or_revive_invalidated_routes() {
    let mut line = Timeline::default();
    let now = Instant::now();
    line.push(packet(7, 104, 83.5, -0.1), now);
    for (generation, tick, seconds) in [(7, 103, 99.), (7, 104, 98.), (6, 110, 102.), (7, 106, 40.)]
    {
        line.push(packet(generation, tick, seconds, 0.5), now);
        assert_eq!(
            line.sample(now + Duration::from_secs(1)),
            Some((83.5, -0.1))
        );
    }
    line.interval = None;
    line.push(packet(7, 100, 90., 0.5), now);
    assert_eq!(line.sample(now), None);
    line.push(packet(7, 105, 84., 0.25), now);
    assert_eq!(line.sample(now), Some((84., 0.25)));
}

#[test]
fn survey_and_modelica_identity_are_required_on_the_wire() -> Result<()> {
    let p = packet(7, 104, 83.51234567898, -0.1);
    let text = serde_json::to_string(&p)?;
    assert!(text.contains("\"sunUp\"") && text.contains("\"terrainId\""));
    let mut decoded: Packet = serde_json::from_str(&text)?;
    assert!(decoded.valid(&p.terrain_id));
    assert_eq!(decoded.value(), p.value());
    assert!(!decoded.valid(&"cd".repeat(32)));
    decoded.rules = "ab".repeat(32);
    assert!(!decoded.valid(&p.terrain_id));
    for invalid in [
        packet(0, 1, 0., 0.),
        packet(1, MAX_SAFE + 1, 0., 0.),
        packet(1, 1, -0.1, 0.),
        packet(1, 1, 1e9 + 1., 0.),
        packet(1, 1, 0., 1.01),
        packet(1, 1, f64::NAN, 0.),
    ] {
        assert!(!invalid.valid(&p.terrain_id));
    }
    Ok(())
}

#[test]
fn legacy_actor_metadata_cannot_opt_itself_into_a_shared_clock() -> Result<()> {
    let read = |actors: Option<&[String]>| {
        Activity::read(
            Path::new("."),
            Path::new("."),
            br#"{"indexed":true,"routes":[{"id":5,"walk":true,"speed":1.0,"offset":0.0,
            "activity":[0,1],"threshold":0.5,"points":[[0,0,0,0],[0,20,0,20]]}]}"#,
            actors,
            |_, name| Ok(name.into()),
        )
    };
    assert!(!read(None)?.shareable());
    assert!(read(Some(&["Person.glb".into()]))?.shareable());
    assert!(read(Some(&["vehicle.glb".into()])).is_err());
    Ok(())
}

#[test]
fn publisher_throttles_pause_and_restarts_even_at_same_time() -> Result<()> {
    let mut host = Host {
        publisher: Publisher::bind("127.0.0.1:0".parse()?)?,
        epoch: None,
        generation: 0,
        period: street_clock::project(0., 0., 0., 0., 0.).period,
    };
    let terrain = "ab".repeat(32);
    let mut line = Timeline::default();
    let at = Instant::now();
    let later = at + Duration::from_secs(1);
    host.update(&mut line, &terrain, Some((at, 1.)), 0.5, at);
    host.update(&mut line, &terrain, Some((at, 1.01)), 0.5, at);
    host.update(&mut line, &terrain, Some((at, 1.)), 0.5, later);
    assert_eq!(line.accepted.as_ref().unwrap().tick, 1);
    host.update(&mut line, &terrain, Some((later, 1.)), 0.25, later);
    assert_eq!(line.accepted.as_ref().unwrap().generation, 2);
    assert_eq!(line.sample(later), Some((1., 0.25)));
    host.update(&mut line, &terrain, None, 0.25, later);
    assert_eq!(line.sample(later), None);
    host.update(&mut line, &terrain, Some((later, 0.)), 0.25, later);
    assert_eq!(line.accepted.as_ref().unwrap().generation, 3);
    Ok(())
}

#[test]
#[ignore = "requires Node 24 and a paired indexed survey in RUMOCA_LAB_SITE and RUMOCA_TERRAIN_TILES"]
fn staged_observer_matches_native_at_twilight() -> Result<()> {
    use flate2::read::GzDecoder;
    use sha2::{Digest, Sha256};
    use std::{fs, io::Read, path::PathBuf, process::Command};

    let root = PathBuf::from(std::env::var("RUMOCA_TERRAIN_TILES")?);
    let index = fs::read(root.join("tiles.json"))?;
    let terrain = format!("{:x}", Sha256::digest(&index));
    let map: serde_json::Value = serde_json::from_slice(&index)?;
    let file = map["activity"].as_str().ok_or("missing activity")?;
    let mut routes = fs::read(root.join(file))?;
    if file.ends_with(".gz") {
        let mut decoded = Vec::new();
        GzDecoder::new(routes.as_slice()).read_to_end(&mut decoded)?;
        routes = decoded;
    }
    let activity: Activity = serde_json::from_slice(&routes)?;
    let mut host = Host {
        publisher: Publisher::bind("127.0.0.1:0".parse()?)?,
        epoch: None,
        generation: 0,
        period: street_clock::project(0., 0., 0., 0., 0.).period,
    };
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
        .output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let rows: Vec<(u32, bool, f64)> = serde_json::from_slice(&output.stdout)?;
    assert_eq!(rows.len(), activity.routes.len());
    let (time, sun) = line.sample(at).unwrap();
    let active = rows.iter().filter(|row| row.1).count();
    assert!(active > 0 && active < rows.len());
    eprintln!(
        "Twilight observer matched {active} active of {} routes",
        rows.len()
    );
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
    Ok(())
}
