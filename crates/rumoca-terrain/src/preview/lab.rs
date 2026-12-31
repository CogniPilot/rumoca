//! Install local surveys into a Lab source checkout and optionally a staged site.
mod scenery;
mod water;

use super::{
    homes::Homes,
    region, streets,
    surface::{Grid, STEP},
};
use crate::{ground::MAX_LEVEL, store::digest};
use anyhow::{Context, Result, ensure};
use flate2::{Compression, write::GzEncoder};
use serde_json::{Value, json};
use std::{
    fmt::Write as _,
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
};

const SIDE: usize = 1 << MAX_LEVEL;

struct City {
    name: &'static str,
    latitude: f64,
    longitude: f64,
    street: [f32; 3],
}

const CITIES: [City; 5] = [
    City {
        name: "GoldenGate",
        latitude: 37.819722222,
        longitude: -122.478611111,
        street: [0.; 3],
    },
    City {
        name: "BearLake",
        latitude: 40.31324,
        longitude: -105.648222,
        street: [0.; 3],
    },
    City {
        name: "Tapawingo",
        latitude: 40.418942929,
        longitude: -86.896193390,
        street: [-210., 337.8, 1.584],
    },
    City {
        name: "Lafayette",
        latitude: 40.41340304,
        longitude: -86.88325765,
        street: [-790., -533.35, 1.553],
    },
    City {
        name: "Indianapolis",
        latitude: 39.75981231,
        longitude: -86.14574080,
        street: [384., -848.5, 1.602],
    },
];

struct Survey {
    city: City,
    source: PathBuf,
    grid: Grid,
    homes: Homes,
    metadata: Value,
    district: Value,
    files: Vec<String>,
}

fn read_json(path: &Path) -> Result<Value> {
    serde_json::from_slice(&fs::read(path).with_context(|| path.display().to_string())?)
        .with_context(|| path.display().to_string())
}

fn write(path: &Path, bytes: impl AsRef<[u8]>) -> Result<()> {
    let mut tmp = tempfile::NamedTempFile::new_in(path.parent().context("No parent")?)?;
    tmp.write_all(bytes.as_ref())?;
    tmp.persist(path)?;
    Ok(())
}

fn read_grid(dir: &Path, size: f32) -> Result<Grid> {
    ensure!(size.is_finite() && size > 0., "Invalid survey width");
    let raw = fs::read(dir.join("ground.bin"))?;
    ensure!(raw.len() == STEP * STEP * 4, "Invalid elevation grid");
    let z: Vec<_> = raw
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect();
    ensure!(z.iter().all(|h| h.is_finite()), "Nonfinite height");
    Ok(Grid { size, z })
}

fn link_or_copy(source: &Path, target: &Path) -> Result<()> {
    if fs::hard_link(source, target).is_err() {
        fs::copy(source, target)?;
    }
    Ok(())
}

// Pack five 10-bit elevation samples in an exactly representable Modelica Real.
// Keep the survey lattice within the browser module size limit.
fn encode_grid(grid: &Grid, range: &[f32], data: &mut String) -> Result<()> {
    let side = STEP.div_ceil(2);
    let cells: Vec<_> = grid
        .z
        .chunks(STEP)
        .step_by(2)
        .flat_map(|row| row.iter().step_by(2).copied())
        .chain(range.iter().copied())
        .collect();
    let min = cells.iter().copied().fold(f32::INFINITY, f32::min).floor();
    let max = cells.iter().copied().fold(f32::NEG_INFINITY, f32::max);
    let step = 0.01f64.max(f64::from(max - min) / 1023.);
    let extended = !range.is_empty();
    writeln!(data, "  constant Boolean extended={extended};")?;
    writeln!(
        data,
        "  constant Integer regionCols={},regionRows={},regionLeft={},regionTop={},regionCells={};",
        region::COLS,
        region::ROWS,
        region::LEFT,
        region::TOP,
        region::BLOCK
    )?;
    let count = cells.len().div_ceil(5);
    writeln!(data, "  constant Integer side={side};")?;
    writeln!(data, "  constant Real datum={min},resolution={step};")?;
    writeln!(data, "  constant Integer words={count};")?;
    writeln!(data, "  constant Real height[words]={{")?;
    for (i, chunk) in cells.chunks(5).enumerate() {
        let mut word = 0u64;
        for (j, &h) in chunk.iter().enumerate() {
            let sample = (f64::from(h - min) / step).round() as u64;
            ensure!(sample <= 1023, "Ground elevation out of range");
            word |= sample << (10 * j);
        }
        write!(data, "{word}.0")?;
        if i + 1 < count {
            data.push(',');
        }
        if i % 32 == 31 {
            data.push('\n');
        }
    }
    data.push_str("};\n");
    Ok(())
}

fn encode_decks(source: &Path, data: &mut String) -> Result<()> {
    let mut rows = Vec::<[f64; 9]>::new();
    for name in ["decks.json", "bridge-decks.json", "river-decks.json"] {
        let path = source.join(name);
        if path.try_exists()? {
            rows.extend(
                serde_json::from_value::<Vec<[f64; 9]>>(read_json(&path)?)
                    .with_context(|| path.display().to_string())?,
            );
        }
    }
    for (i, row) in rows.iter().enumerate() {
        let [_, _, _, u, v, length, width, _, thickness] = *row;
        ensure!(
            (u.hypot(v) - 1.).abs() < 1e-5 && length > 0. && width > 0. && thickness > 0.,
            "Invalid deck axes or dimensions in {} row {i}",
            source.display()
        );
    }
    encode_faces(data, "deck", "decks", &rows)
}

fn encode_faces(data: &mut String, key: &str, field: &str, rows: &[[f64; 9]]) -> Result<()> {
    writeln!(data, "  constant Integer {key}Count={};", rows.len())?;
    write!(data, "  constant Real {field}[{key}Count,9]=")?;
    if rows.is_empty() {
        data.push_str("zeros(0,9);\n");
        return Ok(());
    }
    for (i, row) in rows.iter().enumerate() {
        data.push_str(if i == 0 { "[" } else { ";\n" });
        for (j, value) in row.iter().enumerate() {
            if j > 0 {
                data.push(',');
            }
            write!(data, "{value}")?;
        }
    }
    data.push_str("];\n");
    Ok(())
}

impl City {
    fn site(&self) -> String {
        match self.name {
            "GoldenGate" => "golden-gate".into(),
            "BearLake" => "bear-lake".into(),
            _ => self.name.to_ascii_lowercase(),
        }
    }

    fn coast(&self) -> bool {
        self.name == "GoldenGate"
    }
    fn alpine(&self) -> bool {
        self.name == "BearLake"
    }

    fn destination(&self, grid: &Grid, layers: &[String]) -> Value {
        let preview = json!({"tiles":"tiles.json","layers":layers});
        if self.alpine() {
            return json!({"name":"NeuralEarth · Rocky Mountain National Park","tags":["Outdoor","Robotics"],
            "scenarios":{"Rdd2":"DroneFlight"},"preview":preview,
            "spawnPoints":[
            {"id":"lake","label":"Bear Lake","positionENU":[0,0,grid.at(0.,0.)+30.],"heading":255_f64.to_radians(),"suggest":[{"any":["Multirotor"]}]},
            {"id":"overlook","label":"Mountain overlook","positionENU":[360,400,grid.at(360.,-400.)+240.],"heading":225_f64.to_radians(),"suggest":[{"any":["Multirotor"]}]}
            ]});
        }
        let spawns = [
            ("pacific", "Pacific approach", 1.),
            ("bay", "Bay approach", -1.),
        ]
        .map(|(id, label, side)| {
            let [east, north, height, heading] = crate::rules::bridge_flight::evaluate([
                side,
                crate::rules::suspension_alignment::evaluate([])[5],
            ]);
            json!({"id":id,"label":label,"positionENU":[east,north,height],"heading":heading,
                "orbitAngle":std::f64::consts::PI,"orbitTilt":0.14,
                "suggest":[{"any":["Aircraft","Fixed wing"]}]})
        });
        json!({"name":"NeuralEarth · Golden Gate Bridge","tags":["Outdoor","Aircraft"],
            "scenarios":{"F16":"Flight"},"preview":preview,"spawnPoints":spawns})
    }

    fn key(&self) -> String {
        format!("{}Survey", self.name)
    }

    fn id(&self) -> String {
        format!("RumPakCities.Worlds.{}.World", self.key())
    }

    fn lights(&self) -> String {
        format!("{}-survey", self.name.to_ascii_lowercase())
    }

    fn weather(&self) -> Value {
        let mut record = json!({
            "latitude":self.latitude,"longitude":self.longitude,
            "timeZone":if self.coast() {"America/Los_Angeles"} else if self.alpine() {"America/Denver"} else {"America/Indiana/Indianapolis"},
            "groundLights":if self.alpine() || self.coast() {String::new()} else {self.lights()},
            "orbitalZoom":false,"east":3.4,"north":1.6,"gustiness":1.0,
            "cover":0.45,"cloudBase":1050.0,"cloudTop":2300.0,"visibility":24000.0
        });
        if self.coast() {
            record["winterSnowline"] = json!(1800.);
        }
        record
    }

    // Both the pack-level site registry and standalone scenario compilation
    // require a literal Site declaration.
    fn declaration(&self, name: &str) -> String {
        let mut result = format!(
            "  constant Rumoca.Weather.Site {name}(world=\"{}\"",
            self.id()
        );
        if let Value::Object(fields) = self.weather() {
            for (field, value) in fields {
                result.push_str(&format!(",{field}={value}"));
            }
        }
        result.push_str(");\n");
        result
    }

    fn metadata(
        &self,
        grid: &Grid,
        homes: &Homes,
        layers: &[String],
        garages: &[[f64; 4]],
    ) -> Value {
        if self.alpine() || self.coast() {
            return self.destination(grid, layers);
        }
        let [x, y, heading] = self.street;
        let lift = streets::dimensions().pavement_height;
        let mut spawns = Vec::new();
        let mut anchor = [f64::from(x), f64::from(y)];
        let label = if self.name == "Tapawingo" {
            // The Myers pedestrian deck is a surveyed structure over the river,
            // not part of the bare-earth raster beneath it.
            anchor = [-199.9, 250.];
            spawns.push(json!({"id":"park","label":"Tapawingo Park",
                "positionENU":[anchor[0],anchor[1],grid.at(anchor[0] as f32,-anchor[1] as f32)+4.0],
                "heading":165_f64.to_radians(),"suggest":[{"any":["Multirotor"]}]}));
            spawns.push(json!({"id":"bridge","label":"Myers Pedestrian Bridge",
                "positionENU":[-153.,80.,168.387+4.0],
                "heading":115_f64.to_radians(),"suggest":[{"any":["Multirotor"]}]}));
            for (id, label, position, angle) in [
                ("harrison", "Harrison Bridge", [145, 653, 193], 315_f64),
                ("court", "Courthouse", [100, -60, 218], 75_f64),
            ] {
                spawns.push(json!({"id":id,"label":label,"positionENU":position,
                    "heading":angle.to_radians(),"suggest":[{"any":["Multirotor"]}]}));
            }
            "NeuralEarth · Tapawingo Park to Purdue".to_owned()
        } else {
            format!("{} Survey", self.name)
        };
        spawns.extend([
            json!({"id":"street","label":"Street","positionENU":[x,y,grid.at(x,-y)+lift],
                "heading":heading,"suggest":[{"any":["Ground vehicle"]}]}),
            json!({"id":"above","label":"Aerial","positionENU":[0,0,grid.at(0.,0.)+lift+65.],
                "heading":0.,"suggest":[{"any":["Multirotor"]}]}),
        ]);
        let distance = |s: &[f64; 4]| (s[0] - anchor[0]).hypot(s[1] - anchor[1]);
        if let Some(&[e, n, h, heading]) = garages
            .iter()
            .min_by(|a, b| distance(a).total_cmp(&distance(b)))
        {
            spawns.push(
                json!({"id":"garage","label":"Parking garage","positionENU":[e,n,h],
                "heading":heading,"suggest":[{"any":["Ground vehicle"]}]}),
            );
        }
        spawns.extend(homes.spawns());
        json!({"name":label,"tags":["Outdoor","Robotics"],
            "scenarios":{"Defender110":"DefenderDrive","Rdd2":"DroneFlight"},
            "preview":{"tiles":"tiles.json","layers":layers},
            "spawnPoints":spawns})
    }
}

fn tile_elevations(grid: &Grid, x: usize, z: usize) -> [f32; 2] {
    let span = (STEP - 1) / SIDE;
    let first = x * span;
    grid.z
        .as_chunks::<STEP>()
        .0
        .iter()
        .skip(z * span)
        .take(span + 1)
        .flat_map(|row| &row[first..=first + span])
        .fold([f32::INFINITY, f32::NEG_INFINITY], |[lo, hi], &h| {
            [lo.min(h), hi.max(h)]
        })
}

#[test]
fn district_elevations_include_shared_edges_and_tile_interior() {
    let mut grid = Grid {
        size: 4096.,
        z: vec![2890.; STEP * STEP],
    };
    let span = (STEP - 1) / SIDE;
    grid.z[span * STEP + span] = 3600.;
    grid.z[STEP + 3] = 2770.;
    assert_eq!(tile_elevations(&grid, 0, 0), [2770., 3600.]);
    assert_eq!(tile_elevations(&grid, 1, 1), [2890., 3600.]);
    assert_eq!(tile_elevations(&grid, SIDE - 1, SIDE - 1), [2890., 2890.]);
}

fn district(source: &Path, grid: &Grid, homes: &Homes, files: &mut Vec<String>) -> Value {
    let width = f64::from(grid.size);
    let edge = |i: usize| width * (i as f64 / SIDE as f64 - 0.5);
    let mut tiles = Vec::with_capacity(SIDE * SIDE);
    for z in 0..SIDE {
        for x in 0..SIDE {
            let name = format!("{MAX_LEVEL}-{x}-{z}.glb");
            let [min_y, max_y] = tile_elevations(grid, x, z);
            let mut tile = json!({"id":name,"near":name,"far":name,
                "minY":min_y,"maxY":max_y,
                "minX":edge(x),"maxX":edge(x+1),"minZ":edge(z),"maxZ":edge(z+1)});
            files.push(name);
            let interior = format!("interiors-{x}-{z}.glb");
            if source.join(&interior).is_file() {
                tile["interior"] = json!(interior);
                files.push(interior);
            }
            let obstacles = homes.obstacles(x, z, width as f32);
            if !obstacles.is_empty() {
                tile["obstacles"] = json!(obstacles);
            }
            tiles.push(tile);
        }
    }
    json!({"streaming":{"near":2850,"far":2800,"frustum":true},"tiles":tiles,
        "shelters":homes.shelters().collect::<Vec<_>>()})
}

fn add_corridor(source: &Path, district: &mut Value, files: &mut Vec<String>) -> Result<()> {
    let path = source.join("corridor.json");
    if !path.try_exists()? {
        return Ok(());
    }
    let map = read_json(&path)?;
    let tiles = map["tiles"]
        .as_array()
        .context("Invalid corridor manifest")?;
    let target = district["tiles"]
        .as_array_mut()
        .context("Missing terrain tiles")?;
    let mut hashes = json!({});
    for tile in tiles {
        for key in ["near", "far", "recipe"] {
            let name = tile[key].as_str().context("Missing district resource")?;
            ensure!(
                Path::new(name).file_name().and_then(|s| s.to_str()) == Some(name)
                    && name.starts_with("district-"),
                "Invalid district resource"
            );
            // The offline preview keeps both reference meshes. Each Lab host
            // builds either level from the same decoded recipe.
            if key == "recipe" {
                files.push(name.into());
                let input = fs::File::open(source.join(name))?;
                let mut bytes = Vec::new();
                io::copy(&mut flate2::read::GzDecoder::new(input), &mut bytes)?;
                hashes[name] = json!(digest(&bytes));
            }
        }
        target.push(tile.clone());
    }
    let model = "district-model.json";
    files.push(model.into());
    hashes[model] = json!(digest(&fs::read(source.join(model))?));
    district["hashes"] = hashes;
    district["model"] = json!(model);
    district["streaming"] = json!({"near":365,"far":2700,"height":650,"frustum":true});
    Ok(())
}

fn install_builder(dir: &Path, runtime: Option<&Path>) -> Result<()> {
    let source = runtime.context("Pass --runtime with the wasm-bindgen output directory")?;
    for file in ["city_builder.js", "city_builder_bg.wasm"] {
        write(&dir.join(file), fs::read(source.join(file))?)?;
    }
    Ok(())
}

// The simulation receives all contacts before a player can move. Keep the
// original f32 coordinates independent of visual streaming and LOD changes.
fn pack_contacts(map: &mut Value) -> Result<Vec<u8>> {
    let mut packed = Vec::new();
    let mut count = 0;
    for tile in map["tiles"]
        .as_array_mut()
        .context("Missing survey tiles")?
    {
        let tile = tile.as_object_mut().context("Invalid survey tile")?;
        let Some(rows) = tile.remove("obstacles") else {
            continue;
        };
        let boxes: Vec<[f32; 7]> = serde_json::from_value(rows)?;
        count += boxes.len();
        tile.insert("boxCount".into(), json!(boxes.len()));
        for row in boxes {
            let bytes = row.map(f32::to_le_bytes);
            packed.write_all(bytes.as_flattened())?;
        }
    }
    if count == 0 {
        return Ok(Vec::new());
    }
    map["contacts"] = json!("contacts.f32le.gz");
    Ok(packed)
}

fn write_compressed(path: &Path, bytes: &[u8]) -> Result<()> {
    let mut packed = GzEncoder::new(Vec::new(), Compression::default());
    packed.write_all(bytes)?;
    write(path, packed.finish()?)
}

// Hash decoded inputs so transport compression cannot change a mission.
fn publish_index(dir: &Path, web: Option<&Path>, mut map: Value, activity: bool) -> Result<String> {
    map["streaming"]["initialGround"] = json!(true);
    if map["hashes"].is_null() {
        map["hashes"] = json!({});
    }
    let contacts = pack_contacts(&mut map)?;
    if let Some(rows) = map.as_object_mut().and_then(|m| m.remove("waterTriangles")) {
        let triangles = serde_json::from_value(rows)?;
        let shore = super::shore::pack(triangles);
        let name = "shore.f32le.gz";
        map["shore"] = json!(name);
        map["hashes"][name] = json!(digest(&shore));
        write_compressed(&dir.join(name), &shore)?;
    }
    if !contacts.is_empty() {
        map["hashes"]["contacts.f32le.gz"] = json!(digest(&contacts));
        write_compressed(&dir.join("contacts.f32le.gz"), &contacts)?;
    }
    if activity {
        let routes = fs::read(dir.join("activity.json"))?;
        map["activity"] = json!("activity.json.gz");
        map["hashes"]["activity.json.gz"] = json!(digest(&routes));
        write_compressed(&dir.join("activity.json.gz"), &routes)?;
    }
    let index = "tiles.json";
    if let Some(web) = web {
        if map["model"].is_string() {
            let wasm = "city_builder_bg.wasm";
            map["hashes"][wasm] = json!(digest(&fs::read(web.join(wasm))?));
        }
        for key in ["activity", "contacts", "shore"] {
            if let Some(name) = map[key].as_str() {
                write(&web.join(name), fs::read(dir.join(name))?)?;
            }
        }
    }
    let bytes = serde_json::to_vec(&map)?;
    write(&dir.join(index), &bytes)?;
    if let Some(web) = web {
        write(&web.join(index), &bytes)?;
    }
    Ok(digest(&bytes))
}

#[test]
fn terrain_identity_covers_static_geometry_and_layer_order() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let surface = dir.path().join("river.glb");
    write(&surface, b"first deck")?;
    write(&dir.path().join("trees.glb"), b"canopy")?;
    let publish = |layers: Value| -> Result<String> {
        let mut map = json!({"tiles":[]});
        scenery::bind_layers(dir.path(), &mut map, &layers)?;
        publish_index(dir.path(), None, map, false)
    };
    let layers = json!(["trees.glb", "river.glb"]);
    let id = publish(layers.clone())?;
    assert_eq!(id, publish(layers.clone())?);
    assert_ne!(id, publish(json!(["river.glb", "trees.glb"]))?);
    write(&surface, b"joined deck")?;
    assert_ne!(id, publish(layers)?);
    let index = read_json(&dir.path().join("tiles.json"))?;
    assert_eq!(index["hashes"]["river.glb"], digest(b"joined deck"));
    Ok(())
}

#[test]
fn packed_shoreline_preserves_east_north_pairs_in_the_verified_payload() -> Result<()> {
    let triangle: super::shore::Triangle = [[-2.25, 4.], [12.1, 4.], [-2.25, 8.]];
    let map = json!({"tiles": [], "waterTriangles": [triangle]});
    let dir = tempfile::tempdir()?;
    publish_index(dir.path(), None, map, false)?;
    let map = read_json(&dir.path().join("tiles.json"))?;
    let name = "shore.f32le.gz";
    assert!(map.get("waterTriangles").is_none());
    assert_eq!(map["shore"], name);
    let mut raw = Vec::new();
    let stream = fs::File::open(dir.path().join(name))?;
    io::copy(&mut flate2::read::GzDecoder::new(stream), &mut raw)?;
    assert_eq!(map["hashes"][name], digest(&raw));
    assert_eq!(raw.len(), 24);
    for (bytes, value) in raw.chunks_exact(4).zip(triangle.into_iter().flatten()) {
        assert_eq!(bytes, value.to_le_bytes());
    }
    Ok(())
}

#[test]
fn pack_contacts_keep_tile_order_and_source_precision() -> Result<()> {
    let data: [[f32; 7]; 2] = [
        [-421.625, 310.25, 3175.8623, 0.075, 0.33, 4.2, -1.3],
        [33.0, -243.875, 3048.75, 2.4, 1.7, 0.11, 0.],
    ];
    let mut map = json!({"tiles":[{"obstacles":[data[0]]},{},{"obstacles":[data[1]]}]});
    let dir = tempfile::tempdir()?;
    publish_index(dir.path(), None, map.take(), false)?;
    let map = read_json(&dir.path().join("tiles.json"))?;
    let packed = fs::read(dir.path().join("contacts.f32le.gz"))?;
    let mut raw = Vec::new();
    io::copy(
        &mut flate2::read::GzDecoder::new(packed.as_slice()),
        &mut raw,
    )?;
    assert_eq!(map["hashes"]["contacts.f32le.gz"], digest(&raw));
    assert_eq!(
        raw,
        data.as_flattened()
            .iter()
            .flat_map(|v| v.to_le_bytes())
            .collect::<Vec<_>>()
    );
    assert_eq!(map["tiles"], json!([{"boxCount":1},{},{"boxCount":1}]));
    Ok(())
}

#[cfg(test)]
fn district_fixture(root: &Path) -> Result<Survey> {
    let tile = json!({
        "id":"district-0-0", "recipe":"district-0-0.json.gz",
        "near":"district-0-0-near.glb", "far":"district-0-0-far.glb",
        "obstacles":[[1,2,3,4,5,6,0]]
    });
    let meshes = ["district-0-0-near.glb", "district-0-0-far.glb"];
    for name in meshes {
        write(&root.join(name), b"reference")?;
    }
    write(&root.join("houses.json"), b"[]")?;
    write(&root.join("solids.json"), b"[]")?;
    write(&root.join("ground.glb"), b"ground")?;
    write(&root.join("district-model.json"), b"model")?;
    write_compressed(&root.join("district-0-0.json.gz"), b"recipe")?;
    write(
        &root.join("corridor.json"),
        serde_json::to_vec(&json!({"tiles":[tile]}))?,
    )?;
    let mut district = json!({"tiles":[]});
    let mut files = vec!["ground.glb".into()];
    add_corridor(root, &mut district, &mut files)?;
    Ok(Survey {
        city: CITIES.into_iter().next().unwrap(),
        source: root.to_owned(),
        grid: Grid {
            size: 1.,
            z: vec![],
        },
        homes: Homes::read(root)?,
        metadata: json!({}),
        district,
        files,
    })
}

#[test]
fn native_district_install_shares_inputs_and_leaves_meshes_offline() -> Result<()> {
    let source = tempfile::tempdir()?;
    let root = source.path();
    let survey = district_fixture(root)?;
    let native = tempfile::tempdir()?;
    survey.assets(native.path(), None)?;
    for name in ["district-0-0-near.glb", "district-0-0-far.glb"] {
        assert!(!native.path().join(name).exists());
        assert_eq!(fs::read(root.join(name))?, b"reference");
    }
    for name in ["ground.glb", "district-model.json", "district-0-0.json.gz"] {
        assert_eq!(
            fs::read(native.path().join(name))?,
            fs::read(root.join(name))?
        );
    }
    let web = tempfile::tempdir()?;
    write(&web.path().join("city_builder_bg.wasm"), b"builder")?;
    write(&native.path().join("activity.json"), br#"{"routes":[]}"#)?;
    let id = publish_index(native.path(), Some(web.path()), survey.district, true)?;
    for name in ["tiles.json", "activity.json.gz", "contacts.f32le.gz"] {
        assert_eq!(
            fs::read(web.path().join(name))?,
            fs::read(native.path().join(name))?
        );
    }
    let bytes = fs::read(native.path().join("tiles.json"))?;
    assert_eq!(id, digest(&bytes));
    let map: Value = serde_json::from_slice(&bytes)?;
    for (name, data) in [
        ("district-model.json", b"model".as_slice()),
        ("district-0-0.json.gz", b"recipe"),
        ("city_builder_bg.wasm", b"builder"),
        ("activity.json.gz", br#"{"routes":[]}"#),
    ] {
        assert_eq!(map["hashes"][name], digest(data));
    }
    assert_eq!(map["tiles"][0]["boxCount"], 1);
    assert!(map["tiles"][0].get("obstacles").is_none());
    Ok(())
}

#[test]
fn landscapes_publish_ambient_tracks_without_street_inputs() -> Result<()> {
    let root = tempfile::tempdir()?;
    let grid = Grid {
        size: 4096.,
        z: vec![2890.; STEP * STEP],
    };
    let mut sites = Vec::new();
    for city in CITIES.into_iter().filter(|c| c.alpine() || c.coast()) {
        let site = city.site();
        let source = root.path().join(&site);
        fs::create_dir(&source)?;
        grid.write_heights(&source.join("ground.bin"))?;
        fs::write(source.join("houses.json"), b"[]")?;
        fs::write(source.join("solids.json"), b"[]")?;
        for z in 0..SIDE {
            for x in 0..SIDE {
                fs::File::create(source.join(format!("{MAX_LEVEL}-{x}-{z}.glb")))?;
            }
        }
        let sizes = json!({(site.clone()):grid.size});
        let survey = Survey::read(city, root.path(), &sizes, &source.join("Person.glb"))?;
        let map = &survey.metadata["ambience"];
        assert_eq!(map["ground"][0], 2890.);
        for (key, id) in [
            ("wind", "wind-whoosh"),
            ("gale", "wind1"),
            ("city", "city-outside"),
            ("crickets", "crickets"),
            ("outdoor", "outdoor-ambiance"),
        ] {
            assert_eq!(
                map[key],
                format!("modelica://RumPakStd/Resources/Audio/Effects/{id}.opus")
            );
        }
        assert!(
            survey.metadata["credits"]
                .as_array()
                .unwrap()
                .iter()
                .any(|credit| credit["url"] == "https://opengameart.org/content/outdoor-ambiance")
        );
        sites.push(site);
    }
    sites.sort();
    assert_eq!(sites, ["bear-lake", "golden-gate"]);
    Ok(())
}

impl Survey {
    fn read(city: City, root: &Path, sizes: &Value, person: &Path) -> Result<Self> {
        let site = city.site();
        let source = root.join(&site);
        let width = sizes[&site].as_f64().context("Missing survey size")?;
        let grid = read_grid(&source, width as f32)?;
        let homes = Homes::read(&source)?;
        let tiled_streets = source.join("street-tiles.json").try_exists()?;
        let mut files = scenery::layers(&source, tiled_streets);
        let garages: Vec<[f64; 4]> = if source.join("garage.glb").is_file() {
            serde_json::from_value(read_json(&source.join("garage-spawns.json"))?)?
        } else {
            Vec::new()
        };
        let mut metadata = city.metadata(&grid, &homes, &files, &garages);
        let range = region::read(&source)?;
        if !range.is_empty() {
            let position = region::airfield(grid.size, range);
            metadata["spawnPoints"]
                .as_array_mut()
                .context("Missing spawns")?
                .push(json!({
                "id":"airfield","label":"Purdue Airport · Runway 10","positionENU":position,
                "heading":1.729531647,"suggest":[{"any":["Multirotor"]}]}));
        }
        let ambience = source.join("ambience.json");
        metadata["ambience"] = if (city.alpine() || city.coast()) && !ambience.try_exists()? {
            super::ambience::landscape(&grid)
        } else {
            read_json(&ambience)?
        };
        let mut credits = vec![
            json!({"text":"Outdoor ambiance by vi1e8 (CC BY 3.0)","url":"https://opengameart.org/content/outdoor-ambiance"}),
        ];
        if city.coast() || city.alpine() {
            credits.push(json!({"text":"Elevation from Mapzen Terrain Tiles · USGS","url":"https://registry.opendata.aws/terrain-tiles/"}));
            credits.push(json!({"text":"USGS, USDA, The National Map · Orthoimagery"}));
        }
        if city.coast()
            || city.alpine()
            || files
                .iter()
                .any(|f| matches!(f.as_str(), "signs.glb" | "aeroways.glb" | "rail.glb"))
        {
            credits.push(json!({"text":"© OpenStreetMap contributors (ODbL 1.0)","url":"https://www.openstreetmap.org/copyright"}));
        }
        metadata["credits"] = json!(credits);
        let mut district = district(&source, &grid, &homes, &mut files);
        let shore = source.join(super::shore::FILE);
        if shore.is_file() {
            let triangles: Vec<super::shore::Triangle> =
                serde_json::from_value(read_json(&shore)?)?;
            ensure!(!triangles.is_empty(), "Empty shoreline at {site}");
            district["waterTriangles"] = json!(triangles);
        }
        add_corridor(&source, &mut district, &mut files)?;
        if tiled_streets {
            scenery::add_streets(&source, &mut district, &mut files)?;
        }
        if city.alpine() {
            district["streaming"] = json!({"near":3100,"far":3200,"frustum":true});
        }
        if city.coast() {
            district["streaming"] = json!({"near":4500,"far":18000,"frustum":true});
        }
        for entry in fs::read_dir(&source)? {
            let path = entry?.path();
            if matches!(
                path.extension().and_then(|s| s.to_str()),
                Some("jpg" | "png" | "jpeg")
            ) {
                files.push(
                    path.file_name()
                        .and_then(|s| s.to_str())
                        .context("Invalid texture name")?
                        .to_owned(),
                );
            }
        }
        if !city.coast() && !city.alpine() {
            files.push("street-lights.bin".into());
        }
        if source.join("activity.json").is_file() {
            metadata["preview"]["activity"] = json!("activity.json");
            scenery::add_actors(&source, person, &mut district, &mut files)?;
        }
        files.sort();
        for name in &files {
            ensure!(source.join(name).is_file(), "Missing {site}/{name}");
        }
        Ok(Self {
            city,
            source,
            grid,
            homes,
            metadata,
            district,
            files,
        })
    }

    fn modelica(&mut self, dir: &Path) -> Result<()> {
        let key = self.city.key();
        let package = format!("RumPakCities.Worlds.{key}");
        let declaration = format!(
            "within RumPakCities.Worlds;\npackage {key} \"{} survey\"\n  extends Modelica.Icons.Package;\nend {key};\n",
            self.city.name
        );
        let path = dir.join("package.mo");
        ensure!(
            !path.exists() || fs::read_to_string(&path)? == declaration,
            "Refusing to overwrite an unrelated package"
        );
        write(&path, declaration)?;
        write(
            &dir.join("package.order"),
            if self.city.coast() {
                "TerrainData\nWorld\nFlight\n"
            } else if self.city.alpine() {
                "TerrainData\nWorld\nDroneFlight\n"
            } else {
                "TerrainData\nWorld\nDefenderDrive\nDroneFlight\n"
            },
        )?;
        for (file, body) in [
            ("Flight.mo", include_str!("../../modelica/Survey/Flight.mo")),
            ("World.mo", include_str!("../../modelica/Survey/World.mo")),
            (
                "DroneFlight.mo",
                include_str!("../../modelica/Survey/DroneFlight.mo"),
            ),
            (
                "DefenderDrive.mo",
                include_str!("../../modelica/Survey/DefenderDrive.mo"),
            ),
        ] {
            let model = file.trim_end_matches(".mo");
            if model != "World"
                && !self.metadata["scenarios"]
                    .as_object()
                    .is_some_and(|s| s.values().any(|v| v == model))
            {
                continue;
            }
            write(
                &dir.join(file),
                body.replace("RumPakCities.Worlds.Survey", &package),
            )?;
        }

        let mut data = format!(
            "within {package};\npackage TerrainData\n{}",
            self.city.declaration("site")
        );
        writeln!(data, "  constant Real width={};", self.grid.size)?;
        encode_grid(&self.grid, &region::read(&self.source)?, &mut data)?;
        encode_decks(&self.source, &mut data)?;
        let water = water::inland(&self.source)?;
        encode_faces(&mut data, "water", "water", &water)?;
        data.push_str(&self.homes.terrain());
        data.push_str("\nend TerrainData;\n");
        // The elevation grid, sloped decks and inland water live in the compiled scenario.
        // Changing those contacts must also change the shared terrain ID.
        self.district["terrainDataSha256"] = json!(digest(data.as_bytes()));
        write(&dir.join("TerrainData.mo"), data)
    }

    fn assets(&self, dir: &Path, web: Option<&Site>) -> Result<()> {
        fs::create_dir_all(dir)?;
        let pending = tempfile::tempdir_in(dir)?;
        if let Some(site) = web
            && self.district["model"].is_string()
        {
            install_builder(dir, site.runtime)?;
        }
        for name in &self.files {
            let source = self.source.join(name);
            if web.is_some() && name.ends_with(".glb") {
                let mut file =
                    GzEncoder::new(tempfile::NamedTempFile::new_in(dir)?, Compression::fast());
                io::copy(&mut fs::File::open(source)?, &mut file)?;
                file.finish()?.persist(dir.join(format!("{name}.gz")))?;
            } else {
                // Reinstall by replacement, never truncate an existing hard link.
                let tmp = pending.path().join(name);
                link_or_copy(&source, &tmp)?;
                fs::rename(tmp, dir.join(name))?;
            }
        }
        Ok(())
    }

    fn publish(&mut self, package: &Path, site: Option<&Site>) -> Result<()> {
        let dir = package.join("Resources/Visualization");
        self.assets(&dir, None)?;
        let web = site.map(|site| site.root.join("library/models").join(self.city.id()));
        if let Some(web) = &web {
            self.assets(web, site)?;
        }
        let activity = self.metadata["preview"]["activity"].is_string();
        scenery::bind_layers(
            &dir,
            &mut self.district,
            &self.metadata["preview"]["layers"],
        )?;
        let id = publish_index(&dir, web.as_deref(), self.district.take(), activity)?;
        self.metadata["preview"]["terrainId"] = json!(id);
        self.metadata["preview"]["shadows"] = json!({"span":350,"size":2048});
        write(
            &package.join("model.json"),
            serde_json::to_vec_pretty(&self.metadata)?,
        )
    }

    fn web(&self, root: &Path, catalog: &mut Vec<Value>, sites: &mut Value) -> Result<()> {
        let id = self.city.id();
        if self.files.iter().any(|f| f == "street-lights.bin") {
            let lamps = root.join("sim/ground-lights");
            fs::create_dir_all(&lamps)?;
            write(
                &lamps.join(format!("{}.bin", self.city.lights())),
                fs::read(self.source.join("street-lights.bin"))?,
            )?;
        }
        sites[&id] = self.city.weather();
        let entry = self.metadata.clone();
        let fields = json!({"id":id,"key":self.city.key(),"kind":"Worlds","model":id,
            "environment":id,"description":"Detailed terrain survey",
            "variants":[],"components":[],"resources":[],
            "systems":{"RumPakStd.Entities.Defender110.System":[],"RumPakStd.Entities.Rdd2.Standalone":[]}});
        let Value::Object(mut world) = fields else {
            unreachable!()
        };
        if let Value::Object(metadata) = entry {
            world.extend(metadata);
        }
        if self.city.coast() {
            world.insert(
                "systems".into(),
                json!({"RumPakStd.Entities.F16.System":[]}),
            );
        }
        if self.city.alpine() {
            world.insert(
                "systems".into(),
                json!({"RumPakStd.Entities.Rdd2.Standalone":[]}),
            );
        }
        if let Some(old) = catalog.iter_mut().find(|row| row["id"] == id) {
            *old = Value::Object(world);
        } else {
            catalog.push(Value::Object(world));
        }
        Ok(())
    }
}

fn register(sites: &str, city: &City) -> Result<String> {
    let name = format!("{}Survey", city.name.to_ascii_lowercase());
    let declaration = city.declaration(&name);
    if sites.contains(&declaration) {
        return Ok(sites.to_owned());
    }
    ensure!(
        !sites.contains(&city.id()),
        "A different site is registered for {}",
        city.name
    );
    let (head, tail) = sites
        .rsplit_once("end EarthSites;")
        .context("Missing EarthSites model")?;
    Ok(format!("{head}{declaration}end EarthSites;{tail}"))
}

/// The web site to publish into, and the wasm-bindgen output directory of the
/// browser's district builder that a world with a district model needs there.
pub struct Site<'a> {
    pub root: &'a Path,
    pub runtime: Option<&'a Path>,
}

pub fn install(assets: &Path, root: &Path, site: Option<&Site>) -> Result<()> {
    let pack = root.join("modelica/packs/RumPakCities");
    let person = root.join(
        "modelica/packs/RumPakStd/Entities/Actor/Resources/Visualization/Momentum/Person.glb",
    );
    let worlds = pack.join("Worlds");
    let sizes = read_json(&assets.join("sites.json"))?;
    let order = worlds.join("package.order");
    let mut list = fs::read_to_string(&order)?;
    let registry = pack.join("EarthSites.mo");
    let mut weather = fs::read_to_string(&registry)?;
    let mut surveys = Vec::new();
    for city in CITIES {
        if sizes.get(city.site()).is_none() {
            continue;
        }
        weather = register(&weather, &city)?;
        let key = city.key();
        if !list.lines().any(|l| l == key) {
            writeln!(list, "{key}")?;
        }
        surveys.push(Survey::read(city, assets, &sizes, &person)?);
    }
    ensure!(!surveys.is_empty(), "No supported survey in sites.json");
    for survey in &mut surveys {
        let package = worlds.join(survey.city.key());
        fs::create_dir_all(&package)?;
        survey.modelica(&package)?;
        survey.publish(&package, site)?;
    }
    write(&order, list)?;
    write(&registry, weather)?;
    if let Some(site) = site.map(|site| site.root) {
        let path = site.join("library/catalog.json");
        let earth = site.join("sim/earth-sites.json");
        let mut catalog = read_json(&path)?;
        let mut sites = read_json(&earth)?;
        ensure!(sites.is_object(), "Invalid Earth sites");
        let entries = catalog.as_array_mut().context("Invalid library catalog")?;
        for survey in &surveys {
            survey.web(site, entries, &mut sites)?;
        }
        write(&path, serde_json::to_vec(&catalog)?)?;
        write(&earth, serde_json::to_vec_pretty(&sites)?)?;
    }
    Ok(())
}
