use super::{Action, Catalog, Picker, RenderMode, index, lobby};
use clap::{Args, Parser};
use rumoca_lab_bevy::Result;
use std::{io, path::PathBuf};

/// Run a Modelica world in the native simulator.
#[derive(Parser)]
#[command(
    name = "rumoca-lab-bevy",
    after_help = "Other launch modes:\n  rumoca-lab-bevy WORLD.fmu [REAL_INPUT SPEED]\n  rumoca-lab-bevy --city WORLD_VISUALS AGIBOT_PREVIEW PRESENTATION_JSON WALK_RUNNER [--timings]"
)]
pub struct Options {
    #[command(flatten)]
    pub host: Host,
    #[command(flatten)]
    pub benchmark: super::benchmark::Settings,
    /// Open this world in the launcher
    #[arg(long)]
    pub world: Option<String>,
    /// Select an authored spawn point by ID
    #[arg(long, requires = "world")]
    pub spawn: Option<String>,
    /// Start with an entity by ID or name
    #[arg(long, requires = "world")]
    entity: Option<String>,
    /// Start a local session at a physics fidelity offered by this placement (default full)
    #[arg(long, requires = "entity", conflicts_with_all = ["multiplayer", "fleet", "prepare_session", "prepare_catalog", "check_placements"])]
    fidelity: Option<String>,
    /// Play on the runway or watch an autonomous formation.
    #[arg(long="match",value_enum,requires="entity",conflicts_with_all=["multiplayer","fleet","prepare_session","prepare_catalog","check_placements"])]
    air_match: Option<super::teams::Mode>,
    /// Physics for the other seats, one ID for all or a comma-separated list.
    #[arg(long, requires = "air_match", value_delimiter = ',')]
    npc_fidelity: Vec<String>,
    /// Run a practice formation without stores.
    #[arg(long, requires = "air_match")]
    unarmed: bool,
    /// Join room 1
    #[arg(long, requires = "entity", conflicts_with = "fleet")]
    multiplayer: bool,
    /// Join a particular room
    #[arg(long, requires="entity", value_parser=clap::value_parser!(u32).range(1..=1_000_000))]
    fleet: Option<u32>,
    /// Choose bevy, raster or ray
    #[arg(long, default_value = "bevy")]
    renderer: RenderMode,
    /// Start in borderless fullscreen. Press F11 to toggle while running.
    #[arg(long)]
    pub fullscreen: bool,
    /// Disable engine and impact camera shake and keep the spectator camera steady
    #[arg(long)]
    reduced_motion: bool,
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
            reduced_motion: self.reduced_motion,
            ..Picker::default()
        };
        let Some(world) = &self.world else {
            return Ok(p);
        };
        p.world = index(&catalog.worlds, world)?;
        if let Some(id) = &self.spawn {
            p.explicit_point = true;
            p.point = catalog.worlds[p.world]
                .spawn_points
                .iter()
                .position(|pt| pt.id == *id)
                .ok_or_else(|| io::Error::other(format!("Unknown spawn point {id} in {world}")))?;
        }
        if let Some(entity) = &self.entity {
            p.entity = index(&catalog.entities, entity)?;
            p.point = catalog.worlds[p.world].preferred_point(
                &catalog.entities[p.entity],
                p.explicit_point.then_some(p.point),
            );
            if let Some(mode) = self.air_match {
                p.choose_match(catalog, mode, self.spawn.as_deref())
                    .map_err(io::Error::other)?;
                p.unarmed = self.unarmed;
                p.npc_fidelity = self.npc_fidelity.clone();
            }
            if let Some(id) = &self.fidelity {
                p.select_fidelity(id, catalog)?;
            }
            p.fleet = self.fleet.or(self.multiplayer.then_some(1));
            if p.fleet.is_some() && lobby::supported(&p, catalog).is_none() {
                return Err(io::Error::other(
                    "Multiplayer is unavailable for this world and entity",
                )
                .into());
            }
            if p.formation.is_some() {
                p.lineup(catalog).map_err(io::Error::other)?;
            } else {
                p.apply(Action::Start, catalog);
            }
        }
        Ok(p)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fullscreen_is_opt_in_and_f11_is_reserved_for_the_window() {
        let name = "rumoca-lab-bevy";
        assert!(!Options::parse_from([name]).fullscreen);
        assert!(Options::parse_from([name, "--fullscreen"]).fullscreen);
        assert!(rumoca_lab::actions::Id::key_binding("F11").is_none());
    }

    #[test]
    fn settings_and_placement_are_order_independent() {
        let flags = Options::try_parse_from([
            "rumoca-lab-bevy",
            "--entity",
            "Rdd2",
            "--assets",
            "./assets",
            "--spawn",
            "origin",
            "--world",
            "Empty",
        ])
        .unwrap();
        assert_eq!(flags.entity.as_deref(), Some("Rdd2"));
        assert!(Options::try_parse_from(["rumoca-lab-bevy", "--spawn", "origin"]).is_err());
        assert!(Options::try_parse_from(["rumoca-lab-bevy", "--agibot-runner", "walk"]).is_err());
    }

    #[test]
    fn reduced_motion_is_an_opt_in_camera_setting() {
        let name = "rumoca-lab-bevy";
        assert!(!Options::parse_from([name]).reduced_motion);
        let opts = Options::parse_from([name, "--world", "Empty", "--reduced-motion"]);
        assert!(opts.reduced_motion);
        let help = Options::try_parse_from([name, "--help"]).err().unwrap();
        assert_eq!(help.kind(), clap::error::ErrorKind::DisplayHelp);
        assert!(help.to_string().contains("--reduced-motion"));
    }
}
