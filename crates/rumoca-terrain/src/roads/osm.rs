//! Preserve way order, node identity, layer and direction when clipping OSM
//! road graphs. A geometric crossing alone never creates a junction.
use super::Point;
use crate::{Site, rules::road_section};
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    io::{Read, Write},
    path::Path,
    time::Duration,
};

const OVERPASS: &str = "https://overpass-api.de/api/interpreter";
const HIGHWAYS: &str = "motorway|trunk|primary|secondary|tertiary|unclassified|residential|living_street|motorway_link|trunk_link|primary_link|secondary_link|tertiary_link";
const R: f64 = 6378137.;

#[derive(Deserialize)]
struct Snapshot {
    elements: Vec<Way>,
    osm3s: Option<Value>,
    remark: Option<String>,
}

#[derive(Deserialize)]
struct Way {
    id: u64,
    nodes: Vec<u64>,
    geometry: Vec<Node>,
    tags: BTreeMap<String, String>,
}

#[derive(Deserialize)]
struct Node {
    lon: f64,
    lat: f64,
}

fn query([w, s, e, n]: [f64; 4]) -> String {
    // Include approach nodes just outside the requested tile.
    let lat = |y: f64| (y / R).sinh().atan().to_degrees();
    let lo = |v: f64| (v * 100000.).floor() / 100000. - 0.001;
    let hi = |v: f64| (v * 100000.).ceil() / 100000. + 0.001;
    let bounds = format!(
        "{:.5},{:.5},{:.5},{:.5}",
        lo(lat(s)),
        lo((w / R).to_degrees()),
        hi(lat(n)),
        hi((e / R).to_degrees())
    );
    format!(r#"[out:json][timeout:60];way["highway"~"^({HIGHWAYS})$"]({bounds});out geom;"#)
}

fn download(query: &str) -> Result<Vec<u8>> {
    let mut bytes = vec![];
    ureq::post(OVERPASS)
        .set(
            "User-Agent",
            "Rumoca-Terrain/0.1 (https://github.com/Rumoca/rumoca)",
        )
        .timeout(Duration::from_secs(90))
        .send_form(&[("data", query)])?
        .into_reader()
        .take(64 * 1024 * 1024)
        .read_to_end(&mut bytes)?;
    Ok(bytes)
}

pub(super) fn read(
    site: &Site,
    cache: &Path,
    snapshot: Option<&Path>,
) -> Result<(Value, Vec<Value>)> {
    let query = query(site.bounds);
    let dir = cache.join("roads");
    let file = dir.join(format!("osm-{:x}.json", Sha256::digest(&query)));
    let fetch = snapshot.is_none() && !file.exists();
    let bytes = if fetch {
        download(&query)?
    } else {
        fs::read(snapshot.unwrap_or(&file))?
    };
    let map: Snapshot =
        serde_json::from_slice(&bytes).context("Expected Overpass JSON with out geom")?;
    if let Some(msg) = map.remark {
        anyhow::bail!("Incomplete Overpass response: {msg}");
    }
    let roads = network(map.elements, site.bounds)?;
    ensure!(!roads.is_empty(), "No mapped roads in {}", site.name);
    if fetch {
        fs::create_dir_all(&dir)?;
        let mut staged = tempfile::NamedTempFile::new_in(dir)?;
        staged.write_all(&bytes)?;
        staged.persist(file)?;
    }
    let source = json!({
        "provider":"© OpenStreetMap contributors", "license":"ODbL 1.0",
        "url":"https://www.openstreetmap.org/copyright", "osm3s":map.osm3s,
        "sha256":format!("{:x}",Sha256::digest(&bytes)),
        "widths":"RoadSurvey.Section", "direction":"path order for one-way roads"
    });
    Ok((source, roads))
}

fn network(mut ways: Vec<Way>, bounds: [f64; 4]) -> Result<Vec<Value>> {
    let mut seen = BTreeSet::new();
    let mut shared = BTreeSet::new();
    let mut roads = vec![];
    ways.sort_unstable_by_key(|w| w.id);
    ensure!(
        ways.array_windows().all(|[a, b]| a.id != b.id),
        "Duplicate way in snapshot"
    );
    ways.retain(|w| {
        HIGHWAYS.split('|').any(|tag| tag == w.tag("highway")) && w.tag("area") != "yes"
    });
    for way in &ways {
        ensure!(
            way.geometry.len() == way.nodes.len(),
            "Missing geometry for way {}",
            way.id
        );
        for &id in &way.nodes {
            if !seen.insert(id) {
                shared.insert(id);
            }
        }
    }
    for way in ways {
        let paths = way.paths(&shared, bounds);
        if !paths.is_empty() {
            roads.push(way.road(paths));
        }
    }
    Ok(roads)
}

impl Way {
    fn tag(&self, name: &str) -> &str {
        self.tags.get(name).map_or("", String::as_str)
    }

    fn road(&self, paths: Vec<Vec<Point>>) -> Value {
        let highway = self.tag("highway");
        let (class, kind) = match highway {
            "motorway" | "trunk" => ("S1100", 0.),
            "primary" | "secondary" | "tertiary" => ("S1200", 1.),
            s if s.ends_with("_link") => ("S1630", 4.),
            _ => ("S1400", 2.),
        };
        let bridge = !matches!(self.tag("bridge"), "" | "no" | "false" | "0");
        let level = self
            .tag("layer")
            .parse::<i32>()
            .unwrap_or(i32::from(bridge));
        let oneway = match self.tag("oneway") {
            "yes" | "1" | "true" | "-1" => true,
            "" => {
                matches!(highway, "motorway" | "motorway_link")
                    || self.tag("junction") == "roundabout"
            }
            _ => false,
        };
        let lanes = self.tag("lanes").parse::<u8>().unwrap_or_default();
        let width = self
            .tag("width")
            .trim_end_matches('m')
            .trim()
            .parse::<f64>()
            .unwrap_or_default();
        let [count, half] = road_section::evaluate([kind, oneway.into(), lanes.into(), width]);
        json!({"id":self.id,"name":self.tags.get("name"),"class":class,"highway":highway,"level":level,
            "lanes":count as usize,"halfWidth":half,"bridge":bridge,"oneway":oneway,"paths":paths})
    }

    fn paths(&self, shared: &BTreeSet<u64>, bounds: [f64; 4]) -> Vec<Vec<Point>> {
        let mut points: Vec<_> = self
            .nodes
            .iter()
            .zip(&self.geometry)
            .map(|(&id, p)| {
                (
                    id,
                    [R * p.lon.to_radians(), R * p.lat.to_radians().tan().asinh()],
                )
            })
            .collect();
        if self.tag("oneway") == "-1" {
            points.reverse();
        }
        let mut paths = vec![];
        let mut path = vec![];
        for &[(_, a), (id, b)] in points.array_windows() {
            let Some([u, v]) = clip(a, b, bounds) else {
                continue;
            };
            // A way may touch the boundary exactly at a mapped vertex before
            // following an entirely exterior segment.
            if path.last().is_some_and(|p| *p != u) {
                paths.push(std::mem::take(&mut path));
            }
            if path.is_empty() {
                path.push(u);
            }
            path.push(v);
            if shared.contains(&id) || v != b {
                paths.push(std::mem::take(&mut path));
            }
        }
        if !path.is_empty() {
            paths.push(path);
        }
        paths
    }
}

// Parametric clipping preserves direction even for a way that leaves the
// survey and re-enters along the same boundary.
fn clip(a: Point, b: Point, bounds: [f64; 4]) -> Option<[Point; 2]> {
    let (mut lo, mut hi) = (0_f64, 1_f64);
    for i in 0..2 {
        let d = b[i] - a[i];
        if d == 0. {
            if !(bounds[i]..=bounds[i + 2]).contains(&a[i]) {
                return None;
            }
            continue;
        }
        let p = (bounds[i] - a[i]) / d;
        let q = (bounds[i + 2] - a[i]) / d;
        lo = lo.max(p.min(q));
        hi = hi.min(p.max(q));
    }
    let at = |t: f64| {
        std::array::from_fn(|i| (a[i] + (b[i] - a[i]) * t).clamp(bounds[i], bounds[i + 2]))
    };
    (lo < hi && a != b).then(|| {
        [
            if lo == 0. { a } else { at(lo) },
            if hi == 1. { b } else { at(hi) },
        ]
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn offline_clip_welds_shared_nodes_and_keeps_reverse_traffic_and_levels() -> Result<()> {
        let cache = tempfile::tempdir()?;
        let site = Site {
            bounds: [-100., -100., 100., 100.],
            ..crate::sites::TRAIN
        };
        let file = cache.path().join("graph.json");
        fs::write(&file,json!({"elements":[
            {"id":3,"tags":{"highway":"primary","oneway":"-1","bridge":"yes"},
             "nodes":[1,2,3],"geometry":[{"lat":0,"lon":-0.002},{"lat":0,"lon":0},{"lat":0,"lon":0.002}]},
            {"id":1,"tags":{"highway":"primary_link","oneway":"yes","layer":"2","bridge":"yes"},
             "nodes":[2,4],"geometry":[{"lat":0,"lon":0},{"lat":0.001,"lon":0}]},
            {"id":2,"tags":{"highway":"residential","lanes":"3","width":"10 m"},
             "nodes":[5,6],"geometry":[{"lat":-0.002,"lon":0.0001},{"lat":0.002,"lon":0.0001}]}
        ]}).to_string())?;
        let layer = super::super::network(&site, cache.path(), Some(&file))?;
        let roads = layer["roads"].as_array().unwrap();
        let [ramp, street, bridge] = roads.as_slice() else {
            panic!("missing road")
        };
        assert_eq!(ramp["class"], "S1630");
        assert!(ramp["oneway"] == true && ramp["level"] == 2 && ramp["lanes"] == 1);
        assert!(bridge["bridge"] == true && bridge["level"] == 1 && bridge["lanes"] == 2);
        assert!(bridge["halfWidth"].as_f64() > ramp["halfWidth"].as_f64());
        assert_eq!(
            bridge["paths"],
            json!([[[100., 0.], [0., 0.]], [[0., 0.], [-100., 0.]]])
        );
        assert_eq!(ramp["paths"][0][0], bridge["paths"][1][0]);
        assert!(street["halfWidth"] == 5. && street["lanes"] == 3);
        assert_eq!(street["paths"].as_array().unwrap().len(), 1);
        assert_eq!(layer["decks"], json!([]));
        Ok(())
    }

    #[test]
    fn leaves_and_reenters_the_same_boundary_without_inventing_a_connector() -> Result<()> {
        let way: Way = serde_json::from_value(json!({"id":1,"tags":{"highway":"primary"},
            "nodes":[1,2,3,4],"geometry":[{"lat":0,"lon":0},{"lat":0,"lon":0.002},
                {"lat":0.0002,"lon":0.002},{"lat":0.0002,"lon":0}]}))?;
        let paths = way.paths(&BTreeSet::new(), [-100., -100., 100., 100.]);
        assert_eq!(paths.len(), 2);
        assert_eq!(paths[0][1][0], paths[1][0][0]);
        assert!(paths[0][1][1] < paths[1][0][1]);
        let boundary = way.geometry[1].lon.to_radians() * R;
        let mut point = way;
        point.nodes.insert(2, 5);
        point.geometry.insert(
            2,
            Node {
                lon: 0.003,
                lat: 0.0001,
            },
        );
        let paths = point.paths(&BTreeSet::new(), [-100., -100., boundary, 100.]);
        assert_eq!(paths.len(), 2);
        Ok(())
    }
}
