//! Offline two-region terrain builder and model evaluation.
mod bake;
mod canopy;
mod crossing;
mod fit;
mod geodata;
mod geometry;
mod ground;
mod imagery;
mod inference;
mod interiors;
mod lidar;
mod materials;
mod mesh;
mod observations;
mod parcel;
mod patch;
mod preview;
mod recipe;
mod roads;
mod rules;
mod sites;
mod store;
mod stream;
mod streets;
mod terrain;

// Only generated Rust from the compiler is included in this module.
// SPEC_0021: Exception - only compiler-generated Rust is included; template complexity is governed at its emitter.
#[allow(
    dead_code,
    unexpected_cfgs,
    non_snake_case,
    clippy::all,
    clippy::too_many_lines,
    clippy::excessive_nesting
)]
mod kernel {
    include!(concat!(env!("OUT_DIR"), "/kernel.rs"));
}

use anyhow::{Context, Result};
use clap::{Parser, Subcommand};
use observations::Observation;
use serde_json::json;
use std::{
    path::{Path, PathBuf},
    time::Instant,
};

use serde::Serialize;

pub type Photo = image::RgbImage;

#[derive(Clone, Copy, Serialize)]
pub struct Site {
    pub name: &'static str,
    pub year: u16,
    /// West, south, east, north in EPSG:3857.
    pub bounds: [f64; 4],
}

impl Site {
    pub fn scale(&self) -> f64 {
        1. / ((self.bounds[1] + self.bounds[3]) / (2. * 6378137.)).cosh()
    }
}

pub struct Grid {
    pub width: usize,
    pub height: usize,
    /// North-up heights above bare earth, metres. Missing values are NaN.
    pub surface: Vec<f32>,
    /// NAVD88 elevations, metres, same pixel centres as surface.
    pub ground: Vec<f32>,
}

#[derive(Parser)]
struct Options {
    #[command(subcommand)]
    command: Action,
}

#[derive(Subcommand)]
enum Action {
    /// Draw mapped pedestrian bridges across a terrain cell.
    Crossings,
    /// Write shared street vehicle geometry to stdout.
    Fleet,
    /// Draw mapped railway tracks, platforms and station roofs for one terrain cell.
    Rails,
    /// Project mapped neighbourhoods and major roads into a north-up sound map.
    Ambience(preview::ambience::Options),
    /// Emit a vegetation page from a JSON land-cover observation on stdin.
    Greenery {
        /// Emit the shared two-level tree meshes instead of a placement page.
        #[arg(long)]
        templates: bool,
    },
    /// Sample one moving-window terrain cell and its contact grid.
    Cell(stream::Cell),
    /// Shared surface maps needed by streamed cells.
    Textures {
        #[arg(long)]
        output: PathBuf,
    },
    /// Project mapped buildings and airfield access to an on-demand district recipe.
    Parcels(preview::corridor::parcels::Options),
    /// Compare street activity with a staged Lab site's browser projections. Requires Node.
    CheckActivity {
        #[arg(long)]
        site: PathBuf,
    },
    /// Check bridge clearance and road grades on a baked Indianapolis survey.
    CheckGrades {
        #[arg(long)]
        manifest: PathBuf,
    },
    /// Drape an OpenMapTiles road page on its corresponding elevation grid.
    Streets(preview::streets::page::Options),
    /// Generate airport pavement GLB and runway departures JSON from an Overpass out geom response.
    Aerodrome {
        #[arg(long)]
        input: PathBuf,
        #[arg(long, allow_negative_numbers = true)]
        latitude: f64,
        #[arg(long, allow_negative_numbers = true)]
        longitude: f64,
        #[arg(
            long,
            allow_negative_numbers = true,
            required_unless_present = "index_only"
        )]
        elevation: Option<f32>,
        /// Only write the .json departures sidecar, skipping pavement generation.
        #[arg(long)]
        index_only: bool,
        #[arg(long)]
        output: PathBuf,
    },
    /// Build the Bear Lake mountain survey and viewer assets.
    BearLake {
        #[arg(long)]
        cache: PathBuf,
        #[arg(long)]
        destination: PathBuf,
    },
    /// Fit the roof profile on Lafayette and test on Indianapolis.
    Evaluate {
        #[arg(long)]
        cache: PathBuf,
    },
    /// Publish immutable terrain objects and print the mission digest.
    Build {
        #[arg(long)]
        cache: PathBuf,
        /// Offline Overpass JSON (out geom) covering the Lafayette-area survey.
        #[arg(long)]
        roads_snapshot: Option<PathBuf>,
        /// OSM map.json extract for the Lafayette-area survey, with public POI and building tags.
        #[arg(long)]
        labels_snapshot: Option<PathBuf>,
        #[arg(long)]
        out: PathBuf,
        /// Use experimental aerial residuals for roofs without reliable LiDAR.
        #[arg(long)]
        optical: bool,
        /// Bake only the Tapawingo riverfront using a previously trained model.
        #[arg(long, requires = "weights")]
        tapawingo: bool,
        /// Path to the model object referenced by a verified training pack.
        #[arg(long, requires = "tapawingo")]
        weights: Option<PathBuf>,
    },
    /// Build the Golden Gate reference district from public DEM, orthophotos and a pinned OSM snapshot.
    GoldenGate {
        #[arg(long)]
        cache: PathBuf,
        #[arg(long)]
        destination: PathBuf,
        #[arg(long)]
        buildings: PathBuf,
    },
    /// Convert a verified mission pack into local viewer assets.
    Preview {
        /// Directory of pinned OpenStreetMap extracts and regional elevation and image caches.
        #[arg(long)]
        region: Option<PathBuf>,
        #[arg(long)]
        out: PathBuf,
        #[arg(long)]
        destination: PathBuf,
        id: String,
    },
    /// Install generated EarthWorld models in a local Lab source checkout.
    Lab {
        #[arg(long)]
        assets: PathBuf,
        #[arg(long)]
        root: PathBuf,
        #[arg(long)]
        site: Option<PathBuf>,
        /// wasm-bindgen output directory of the browser's district builder.
        /// A site with a district model needs it.
        #[arg(long, requires = "site")]
        runtime: Option<PathBuf>,
    },
    /// Generate one optical building GLB from a recipe object and its pinned model.
    Tile {
        #[arg(long)]
        out: PathBuf,
        #[arg(long)]
        destination: PathBuf,
        /// Content-addressed recipe filename from a level 2 or 3 manifest tile.
        recipe: String,
    },
    /// Check a specific mission manifest and every referenced object.
    Verify {
        #[arg(long)]
        out: PathBuf,
        id: String,
    },
}

struct Survey {
    site: Site,
    photo: Photo,
    grid: Grid,
    footprints: sites::Footprints,
    data: Vec<Option<Observation>>,
}

impl Survey {
    fn read(site: Site, cache: &Path) -> Result<Self> {
        let start = Instant::now();
        let grid = lidar::load(&site, cache)?;
        eprintln!(
            "{} LiDAR in {:.1}s",
            site.name,
            start.elapsed().as_secs_f32()
        );
        let photo = imagery::load(&site, cache)?;
        let footprints = sites::footprints(&site)?;
        let data = footprints
            .shapes
            .iter()
            .map(|p| observations::measure(&site, &photo, &grid, p))
            .collect();
        eprintln!(
            "{} prepared in {:.1}s",
            site.name,
            start.elapsed().as_secs_f32()
        );
        Ok(Self {
            site,
            photo,
            grid,
            footprints,
            data,
        })
    }

    fn report(&self, model: &fit::Model) -> Result<serde_json::Value> {
        Ok(json!({
            "region":self.site, "footprints": self.footprints.ids.len(),
            "measured":self.data.iter().flatten().filter(|r|r.reference.is_some()).count(),
            "usable":self.data.iter().flatten().count(),
            "geometry":fit::scores(model,&self.data,false)?,
            "optical_residual":fit::scores(model,&self.data,true)?
        }))
    }
}

fn run(cache: &Path, out: Option<&Path>, optical: bool, sources: bake::Snapshots) -> Result<()> {
    let train = Survey::read(sites::TRAIN, cache).context("Lafayette training survey")?;
    let start = Instant::now();
    let model = fit::train(&train.data)?;
    eprintln!("Fit in {:.1}s", start.elapsed().as_secs_f32());
    let test = Survey::read(sites::HOLDOUT, cache).context("Indianapolis evaluation survey")?;
    let metrics = json!({"training":train.report(&model)?, "holdout":test.report(&model)?});
    if let Some(root) = out {
        let store = store::Store::new(root)?;
        let weights = store.json(&model)?;
        let regions = [
            bake::region(&store, &train, &model, &weights, optical, cache, sources)?,
            bake::region(
                &store,
                &test,
                &model,
                &weights,
                optical,
                cache,
                Default::default(),
            )?,
        ];
        let id = store.finish(&json!({"version":1,"crs":"EPSG:3857","elevations":"NAVD88",
            "surveys":"Indiana GIO, CC0 1.0","model":weights,"optical":optical,
            "evaluation":metrics,"regions":regions}))?;
        store::verify(root, &id)?;
        println!("{id}");
    } else {
        println!("{}", serde_json::to_string_pretty(&metrics)?);
    }
    Ok(())
}

fn riverfront(
    cache: &Path,
    root: &Path,
    source: &Path,
    optical: bool,
    sources: bake::Snapshots,
) -> Result<()> {
    let model = fit::Model::decode(&std::fs::read(source)?)?;
    let survey = Survey::read(sites::TAPAWINGO, cache)?;
    let store = store::Store::new(root)?;
    let weights = store.json(&model)?;
    let region = bake::region(&store, &survey, &model, &weights, optical, cache, sources)?;
    let id = store.finish(&json!({"version":1,"crs":"EPSG:3857","elevations":"NAVD88",
        "surveys":"Indiana GIO, CC0 1.0","model":weights,"optical":optical,"regions":[region]}))?;
    store::verify(root, &id)?;
    println!("{id}");
    Ok(())
}

fn main() -> Result<()> {
    match Options::parse().command {
        Action::Crossings => preview::river::mapped::write(),
        Action::Fleet => {
            use std::io::Write;
            std::io::stdout().write_all(&preview::parked::fleet_bytes()?)?;
            Ok(())
        }
        Action::Rails => preview::rail::write(),
        Action::Ambience(options) => options.write(),
        Action::Greenery { templates } => preview::greenery::write(templates),
        Action::Cell(cell) => cell.write(),
        Action::Textures { output } => preview::landscape::textures(&output),
        Action::Parcels(options) => options.write(),
        Action::Streets(options) => options.write(),
        Action::CheckActivity { site } => preview::streets::activity::replay::check(&site),
        Action::CheckGrades { manifest } => preview::streets::grade::survey::check(&manifest),
        Action::Aerodrome {
            input,
            latitude,
            longitude,
            elevation,
            index_only,
            output,
        } => {
            let sidecar = output.with_extension("json");
            anyhow::ensure!(index_only || sidecar != output, "Provide a GLB output path");
            anyhow::ensure!(
                input != sidecar && input != output,
                "Choose an output basename distinct from the OSM input"
            );
            let bytes = std::fs::read(input)?;
            let starts = preview::aeroway::departures(&bytes, latitude, longitude)?;
            if !index_only {
                let elevation = elevation.context("Airport elevation required for pavement")?;
                let glb = preview::aeroway::dynamic(&bytes, latitude, longitude, elevation)?;
                std::fs::write(output, glb)?;
            }
            std::fs::write(sidecar, serde_json::to_vec_pretty(&starts)?)?;
            Ok(())
        }
        Action::BearLake { cache, destination } => preview::bear_lake::export(&cache, &destination),
        Action::Evaluate { cache } => run(&cache, None, false, Default::default()),
        Action::Build {
            cache,
            out,
            optical,
            weights,
            roads_snapshot,
            labels_snapshot,
            ..
        } => {
            let sources = bake::Snapshots {
                roads: roads_snapshot,
                labels: labels_snapshot,
            };
            match weights {
                Some(source) => riverfront(&cache, &out, &source, optical, sources),
                None => run(&cache, Some(&out), optical, sources),
            }
        }
        Action::GoldenGate {
            cache,
            destination,
            buildings,
        } => preview::bay::export(&cache, &destination, &buildings),
        Action::Preview {
            region,
            out,
            destination,
            id,
        } => preview::export(&out, &id, &destination, region.as_deref()),
        Action::Lab {
            assets,
            root,
            site,
            runtime,
        } => {
            let site = site.as_deref().map(|root| preview::lab::Site {
                root,
                runtime: runtime.as_deref(),
            });
            preview::lab::install(&assets, &root, site.as_ref())
        }
        Action::Tile {
            out,
            destination,
            recipe,
        } => recipe::export(&out, &recipe, &destination),
        Action::Verify { out, id } => store::verify(&out, &id),
    }
}

#[test]
fn aerodrome_menu_can_list_departures_without_airport_elevation() {
    let args = [
        "rumoca-terrain",
        "aerodrome",
        "--latitude",
        "-24",
        "--longitude",
        "32",
        "--input",
        "osm.json",
        "--output",
        "airport.glb",
    ];
    assert!(Options::try_parse_from(args).is_err());
    assert!(Options::try_parse_from(args.into_iter().chain(["--index-only"])).is_ok());
    assert!(Options::try_parse_from(args.into_iter().chain(["--elevation", "140"])).is_ok());
}
