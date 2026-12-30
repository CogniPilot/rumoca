//! File adapter for standalone street generation.
use crate::streets::page::Recipe;
use anyhow::Result;
use std::{fs, path::PathBuf};
#[derive(clap::Args)]
pub(crate) struct Options {
    #[arg(long)]
    input: PathBuf,
    #[arg(long, allow_negative_numbers = true)]
    latitude: f64,
    #[arg(long, allow_negative_numbers = true)]
    longitude: f64,
    /// North-up raster with the same vertices as the ground GLB.
    #[arg(long)]
    heights: PathBuf,
    #[arg(long)]
    output: PathBuf,
    /// Emit ambient paths using mapped frontage and the same pavement axes.
    #[arg(long)]
    activity: Option<PathBuf>,
}

impl Options {
    pub(crate) fn write(self) -> Result<()> {
        let recipe = Recipe {
            latitude: self.latitude,
            longitude: self.longitude,
            map: serde_json::from_slice(&fs::read(self.input)?)?,
            grid: serde_json::from_slice(&fs::read(self.heights)?)?,
        };
        if let Some(footprints) = self.activity {
            recipe.grid.check()?;
            let chart = crate::geodata::Chart::new(recipe.latitude, recipe.longitude);
            let spans = crate::streets::page::spans(recipe.map, chart, &recipe.grid)?;
            return super::activity::page(&spans, &recipe.grid, &footprints, &self.output);
        }
        fs::write(self.output, recipe.generate()?)?;
        Ok(())
    }
}
