use super::{Action, Catalog, Picker, RenderMode, index, lobby};
use clap::{Args, Parser};
use rumoca_bevy::Result;
use std::{io, path::PathBuf};

/// Run a Modelica world in the native simulator.
#[derive(Parser)]
#[command(
    name = "rumoca-bevy",
    after_help = "Other launch modes:\n  rumoca-bevy WORLD.fmu [REAL_INPUT SPEED]\n  rumoca-bevy --city WORLD_VISUALS AGIBOT_PREVIEW PRESENTATION_JSON WALK_RUNNER [--timings]"
)]
pub struct Options {
    #[command(flatten)]
    pub host: Host,
    /// Open this world in the launcher
    #[arg(long)]
    pub world: Option<String>,
    /// Select an authored spawn point by ID
    #[arg(long, requires = "world")]
    pub spawn: Option<String>,
    /// Start with an entity by ID or name
    #[arg(long, requires = "world")]
    entity: Option<String>,
    /// Join room 1
    #[arg(long, requires = "entity", conflicts_with = "fleet")]
    multiplayer: bool,
    /// Join a particular room
    #[arg(long, requires="entity", value_parser=clap::value_parser!(u32).range(1..=1_000_000))]
    fleet: Option<u32>,
    /// Choose bevy, raster or ray
    #[arg(long, default_value = "bevy")]
    renderer: RenderMode,
    /// Save an image and visibility check for each placement
    #[arg(long, value_name = "DIR")]
    pub check_placements: Option<PathBuf>,
    /// Prepare the selected local Modelica scenario for the web and native players.
    #[arg(long,value_name="DIR",requires="entity",conflicts_with_all=["check_placements","fleet","multiplayer","sessions"])]
    pub prepare_session: Option<PathBuf>,
    /// Build every supported session, optionally filtered by world, spawn and entity.
    #[arg(long,value_name="DIR",conflicts_with_all=["prepare_session","check_placements","fleet","multiplayer","sessions"])]
    pub prepare_catalog: Option<PathBuf>,
}

pub const WORKSPACE: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../..");

#[derive(Args, Clone)]
pub struct Host {
    /// Rumoca source checkout
    #[arg(long, default_value=WORKSPACE)]
    pub root: PathBuf,
    /// Staged sim/assets directory
    #[arg(long)]
    pub assets: Option<PathBuf>,
    /// Compiler executable
    #[arg(long, default_value = "rumoca")]
    pub rumoca: PathBuf,
    /// Assembled Modelica library
    #[arg(long)]
    pub modelica: Option<PathBuf>,
    /// Read trusted prepared sessions from DIR, compiling unlisted placements from source.
    #[arg(long, value_name = "DIR")]
    pub sessions: Option<PathBuf>,
    /// Optional AgiBot mesh and motion preview directory
    #[arg(long)]
    pub agibot: Option<PathBuf>,
    /// Local walking controller
    #[arg(long, requires = "agibot")]
    pub agibot_runner: Option<PathBuf>,
    /// Discovery and signaling configuration file
    #[arg(long)]
    pub network: Option<PathBuf>,
    /// Base URL for browser-only views
    #[arg(long, default_value = "https://cognipilot.github.io/rumoca/sim/")]
    pub web_url: String,
}

impl Options {
    pub fn picker(&self, catalog: &Catalog) -> Result<Picker> {
        let mut p = Picker {
            renderer: self.renderer,
            ..Picker::default()
        };
        let Some(world) = &self.world else {
            return Ok(p);
        };
        p.world = index(&catalog.worlds, world)?;
        if let Some(id) = &self.spawn {
            p.point = catalog.worlds[p.world]
                .spawn_points
                .iter()
                .position(|pt| pt.id == *id)
                .ok_or_else(|| io::Error::other(format!("Unknown spawn point {id} in {world}")))?;
        }
        if let Some(entity) = &self.entity {
            p.entity = index(&catalog.entities, entity)?;
            p.fleet = self.fleet.or(self.multiplayer.then_some(1));
            if p.fleet.is_some() && lobby::supported(&p, catalog).is_none() {
                return Err(io::Error::other(
                    "Multiplayer is unavailable for this world and entity",
                )
                .into());
            }
            p.apply(Action::Start, catalog);
        }
        Ok(p)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn settings_and_placement_are_order_independent() {
        let flags = Options::try_parse_from([
            "rumoca-bevy", "--entity", "Rdd2", "--assets", "./assets", "--spawn", "origin", "--world",
            "Empty",
        ])
        .unwrap();
        assert_eq!(flags.entity.as_deref(), Some("Rdd2"));
        assert!(Options::try_parse_from(["rumoca-bevy", "--spawn", "origin"]).is_err());
        assert!(Options::try_parse_from(["rumoca-bevy", "--agibot-runner", "walk"]).is_err());
    }
}
