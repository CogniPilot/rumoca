//! Extract outlying districts from the approach survey in the Tapawingo ENU frame.
mod airside;
pub(crate) mod parcels;
use super::region::{self, Heights};
use crate::{
    Photo, Site,
    inference::Model,
    observations,
    parcel::{self, Input},
    rules,
    sites::{self, TAPAWINGO},
};
use anyhow::{Context, Result, ensure};
use flate2::{Compression, write::GzEncoder};
use geo::{Area, BooleanOps, Centroid, Intersects, MinimumRotatedRect, Polygon, Rect};
use glam::{DVec2, Vec2};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Deserialize)]
struct Collection {
    features: Vec<Footprint>,
}

#[derive(Deserialize)]
struct Footprint {
    id: String,
    properties: BTreeMap<String, String>,
    geometry: Value,
}

struct Survey {
    sample: Site,
    photo: Photo,
    half: f64,
}

impl Survey {
    fn input(
        &self,
        frame: &Heights,
        id: &str,
        poly: &Polygon,
        program: u8,
    ) -> Option<([i32; 2], Input)> {
        let p = poly.centroid()?;
        let [x, y] = TAPAWINGO.local(p.x(), p.y());
        let [include, column, row, dx, dy] =
            rules::corridor::evaluate([x.into(), y.into(), self.half]);
        if include < 0.5 {
            return None;
        }
        let (features, roof) = observations::optical(&self.sample, &self.photo, poly)?;
        let seed = Sha256::digest(format!("{}/{id}", TAPAWINGO.name));
        let district = Sha256::digest(format!("{}/{}/{}", TAPAWINGO.name, dx as i32, dy as i32));
        let input = Input {
            seed: u64::from_le_bytes(seed[..8].try_into().ok()?),
            district: [district[0], district[1]],
            program,
            proxy: None,
            court: None,
            garage: None,
            mapped: None,
            street: None,
            area: poly.unsigned_area() * TAPAWINGO.scale().powi(2),
            outline: TAPAWINGO.ring(poly.exterior()),
            holes: poly.interiors().iter().map(|r| TAPAWINGO.ring(r)).collect(),
            base: frame.at(x, -y),
            roof,
            features,
        };
        Some(([column as i32, row as i32], input))
    }

    fn groups(
        &self,
        frame: &Heights,
        cache: &Path,
        trees: &mut Vec<[f32; 5]>,
    ) -> Result<BTreeMap<[i32; 2], Vec<Input>>> {
        let [w, s, e, n] = TAPAWINGO.bounds;
        let [a, b, c, d] = self.sample.bounds;
        let core = Rect::new([w, s], [e, n]).to_polygon();
        let outer = Rect::new([a, b], [c, d]).to_polygon();
        let data: Collection = serde_json::from_slice(&fs::read(cache.join("buildings.geojson"))?)?;
        let airfield = airside::Pavement::read(&cache.join("aeroways.geojson"))?;
        let mut groups: BTreeMap<_, Vec<_>> = BTreeMap::new();
        for row in data.features {
            let program = crate::bake::labels::program(&row.properties);
            for (part, poly) in polygons(row.geometry)?.into_iter().enumerate() {
                if !poly.intersects(&outer) {
                    continue;
                }
                let pieces = poly.intersection(&outer).difference(&core);
                for (i, poly) in pieces.into_iter().enumerate() {
                    let id = format!("{}:{part}:{i}", row.id);
                    if let Some((cell, mut input)) = self.input(frame, &id, &poly, program) {
                        airfield.classify(&mut input, &row.properties);
                        groups.entry(cell).or_default().push(input);
                    }
                }
            }
        }
        clear_roofs(trees, &groups);
        Ok(groups)
    }
}

pub(super) fn polygons(mut geometry: Value) -> Result<Vec<Polygon>> {
    use geo::{LineString, Validation};
    let coords = geometry["coordinates"].take();
    let rings: Vec<Vec<Vec<[f64; 2]>>> = match geometry["type"].as_str() {
        Some("Polygon") => vec![serde_json::from_value(coords)?],
        Some("MultiPolygon") => serde_json::from_value(coords)?,
        _ => return Ok(vec![]),
    };
    Ok(rings
        .into_iter()
        .filter_map(|part| {
            let mut lines = part.into_iter().map(|points| {
                LineString::from(points.into_iter().map(sites::mercator).collect::<Vec<_>>())
            });
            let poly = Polygon::new(lines.next()?, lines.collect());
            poly.is_valid().then_some(poly)
        })
        .collect())
}

fn clear_roofs(trees: &mut Vec<[f32; 5]>, groups: &BTreeMap<[i32; 2], Vec<Input>>) {
    use geo::{BoundingRect, Point};
    let roofs: Vec<_> = groups
        .values()
        .flatten()
        .filter_map(|input| {
            let poly = Polygon::<f32>::new(input.outline.clone().into(), vec![]);
            Some((poly.bounding_rect()?, poly))
        })
        .collect();
    trees.retain(|&[x, y, ..]| {
        let p = Point::new(x, y);
        !roofs
            .iter()
            .any(|(bounds, poly)| bounds.intersects(&p) && poly.intersects(&p))
    });
}

// One oriented collision proxy per inferred exterior keeps the page independent of LOD.
fn proxy(input: &Input, model: &Model) -> Result<[f32; 7]> {
    let points: Vec<_> = input
        .outline
        .iter()
        .map(|&[x, y]| (x as f64, y as f64))
        .collect();
    let rect = Polygon::new(points.into(), vec![])
        .minimum_rotated_rect()
        .context("Degenerate footprint")?;
    let p = |i: usize| {
        let v = rect.exterior().0[i];
        DVec2::new(v.x, v.y)
    };
    let (a, b) = (p(1) - p(0), p(3) - p(0));
    let c = (p(0) + p(2)) * 0.5;
    let half = f64::from(input.building(TAPAWINGO.name, input.profile(model)?).height) * 0.5;
    ensure!(
        a.length() > 0. && b.length() > 0.,
        "Invalid district obstacle"
    );
    Ok([
        c.x,
        c.y,
        f64::from(input.base) + half,
        a.length() / 2.,
        b.length() / 2.,
        half,
        a.to_angle(),
    ]
    .map(|v| v as f32))
}

fn tile(out: &Path, cell: [i32; 2], inputs: &mut [Input], model: &Model) -> Result<Value> {
    let [x, z] = cell;
    let id = format!("district-{x}-{z}");
    inputs.sort_unstable_by_key(|i| i.seed);
    let mut tile = recipe(out, &id, inputs, |near| {
        parcel::generate(model, inputs, near)
    })?;
    let mut min = Vec2::splat(f32::INFINITY);
    let mut max = -min;
    for &[east, north] in inputs.iter().flat_map(|p| &p.outline) {
        let p = Vec2::new(east, -north);
        min = min.min(p);
        max = max.max(p);
    }
    let rows = inputs
        .iter()
        .map(|p| proxy(p, model))
        .collect::<Result<Vec<_>>>()?;
    tile["obstacles"] = json!(rows);
    tile["minX"] = json!(min.x);
    tile["maxX"] = json!(max.x);
    tile["minZ"] = json!(min.y);
    tile["maxZ"] = json!(max.y);
    Ok(tile)
}

pub(super) fn recipe<T: Serialize + ?Sized>(
    out: &Path,
    id: &str,
    source: &T,
    generate: impl Fn(bool) -> Result<Vec<u8>>,
) -> Result<Value> {
    let near = format!("{id}-near.glb");
    let far = format!("{id}-far.glb");
    let recipe = format!("{id}.json.gz");
    let mut compressed = GzEncoder::new(vec![], Compression::fast());
    serde_json::to_writer(&mut compressed, source)?;
    fs::write(out.join(&recipe), compressed.finish()?)?;
    fs::write(out.join(&near), generate(true)?)?;
    fs::write(out.join(&far), generate(false)?)?;
    Ok(json!({"id":id,"recipe":recipe,"near":near,"far":far}))
}

pub(super) fn export(
    frame: &Heights,
    out: &Path,
    weights: &Path,
    cache: &Path,
    photo: Photo,
    mut tiles: Vec<Value>,
    trees: &mut Vec<[f32; 5]>,
) -> Result<()> {
    let bytes = fs::read(weights)?;
    let model = Model::decode(&bytes)?;
    let [w, _, e, _] = TAPAWINGO.bounds;
    let survey = Survey {
        sample: region::sample(),
        photo,
        half: (e - w) * TAPAWINGO.scale() / 2.,
    };
    let groups = survey.groups(frame, cache, trees)?;
    let count: usize = groups.values().map(Vec::len).sum();
    ensure!(count > 0, "Empty extension");
    eprintln!(
        "{} ground patches and {count} buildings in {} districts",
        tiles.len(),
        groups.len()
    );
    for (cell, mut inputs) in groups {
        tiles.push(tile(out, cell, &mut inputs, &model)?);
    }
    fs::write(out.join("district-model.json"), bytes)?;
    fs::write(
        out.join("corridor.json"),
        serde_json::to_vec(&json!({"tiles":tiles}))?,
    )?;
    Ok(())
}

#[test]
fn adjoining_parcels_have_single_owners() {
    let owner = |x, y| rules::corridor::evaluate([x, y, 900.]);
    assert_eq!(owner(899., 10.)[0], 0.);
    assert_eq!(owner(-900., 900.)[0], 0.);
    assert_eq!(owner(-901., 900.)[..3], [1., -4., -3.]);
}
