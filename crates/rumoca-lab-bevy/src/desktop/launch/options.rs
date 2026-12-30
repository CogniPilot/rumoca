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
    /// Replay a v1 weather file saved in Lab, including its UTC epoch and timed overrides
    #[arg(long, value_name = "FILE", conflicts_with_all = ["prepare_session", "prepare_catalog"])]
    pub weather_file: Option<PathBuf>,
    /// Require the selected world's published terrain index SHA-256
    #[arg(long, requires = "world")]
    terrain_id: Option<String>,
    /// Select an authored spawn point by ID
    #[arg(long, requires = "world")]
    pub spawn: Option<String>,
    /// Start with an entity by ID or name
    #[arg(long, requires = "world")]
    entity: Option<String>,
    /// Publish committed time and daylight for observers of this survey
    #[arg(long, value_name = "IP:PORT", requires_all = ["world", "entity"], conflicts_with_all = ["traffic_follow", "prepare_catalog", "prepare_session", "check_placements"])]
    pub traffic_host: Option<std::net::SocketAddr>,
    /// Follow a survey traffic clock at ws://host:port/traffic
    #[arg(long, value_name = "URL", requires = "world", conflicts_with_all = ["prepare_catalog", "prepare_session", "check_placements"])]
    pub traffic_follow: Option<String>,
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
    /// Compare each generated district mesh with its offline reference and exit
    #[arg(long, num_args = 2, value_names = ["TILES", "REFERENCE"], exclusive = true)]
    check_meshes: Option<Vec<PathBuf>>,
    /// Compare a staged site's traffic observer with the native clock and exit. Requires Node 24.
    #[arg(long, num_args = 2, value_names = ["TILES", "SITE"], exclusive = true)]
    check_traffic: Option<Vec<PathBuf>>,
}

pub const WORKSPACE: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../..");

#[derive(Args, Clone)]
pub struct Host {
    /// Rumoca source checkout
    #[arg(long, default_value=WORKSPACE)]
    pub root: PathBuf,
    /// Staged sim/assets directory, with optional sibling earth-sites.json and ground-lights/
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
    /// Run a requested survey check, which needs neither a catalog nor a window.
    pub fn check_survey(&self) -> Option<Result<()>> {
        if let Some([tiles, reference]) = self.check_meshes.as_deref() {
            return Some(super::catalog::check_meshes(tiles, reference));
        }
        if let Some([tiles, site]) = self.check_traffic.as_deref() {
            return Some(super::view::activity::clock::check(tiles, site));
        }
        None
    }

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
        if let Some(expected) = &self.terrain_id
            && catalog.worlds[p.world].preview.terrain_id.as_ref() != Some(expected)
        {
            return Err(io::Error::other(format!(
                "This session requires a different terrain snapshot for {world}"
            ))
            .into());
        }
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
    fn traffic_authority_is_explicit_and_exclusive() {
        let mut args = vec!["lab", "--world", "survey", "--traffic-host", "127.0.0.1:0"];
        assert!(Options::try_parse_from(&args).is_err());
        args.extend(["--entity", "aircraft"]);
        assert!(Options::parse_from(&args).traffic_host.is_some());
        args.extend(["--traffic-follow", "ws://localhost:9000/traffic"]);
        assert!(Options::try_parse_from(&args).is_err());
        args.drain(3..5);
        assert!(Options::parse_from(&args).traffic_follow.is_some());
    }

    #[test]
    fn weather_replay_can_be_selected_with_a_world_or_at_launch() {
        let name = "rumoca-lab-bevy";
        assert!(Options::parse_from([name]).weather_file.is_none());
        let file = "tests/weather-replay.json";
        for arguments in [
            vec![name, "--weather-file", file],
            vec![
                name,
                "--weather-file",
                file,
                "--world",
                "Survey",
                "--entity",
                "Rdd2",
            ],
        ] {
            assert_eq!(
                Options::parse_from(arguments).weather_file,
                Some(file.into())
            );
        }
        assert!(
            Options::try_parse_from([name, "--weather-file", file, "--prepare-catalog", "out"])
                .is_err()
        );
    }

    #[test]
    fn pinned_terrain_must_match_the_selected_world() {
        let hash = "a".repeat(64);
        let name = "rumoca-lab-bevy";
        assert!(Options::try_parse_from([name, "--terrain-id", &hash]).is_err());
        let opts = Options::parse_from([name, "--world", "Survey", "--terrain-id", &hash]);
        let mut world = super::super::catalog::Item::default();
        world.id = "Survey".into();
        let mut catalog = Catalog {
            host: opts.host.clone(),
            worlds: vec![world],
            entities: vec![],
        };
        assert!(opts.picker(&catalog).is_err());
        catalog.worlds[0].preview.terrain_id = Some("b".repeat(64));
        assert!(opts.picker(&catalog).is_err());
        catalog.worlds[0].preview.terrain_id = Some(hash);
        assert!(opts.picker(&catalog).is_ok());
    }

    #[test]
    fn survey_checks_take_two_directories_and_run_alone() {
        let name = "rumoca-lab-bevy";
        assert!(Options::parse_from([name]).check_survey().is_none());
        for flag in ["--check-meshes", "--check-traffic"] {
            assert!(Options::try_parse_from([name, flag, "tiles"]).is_err());
            assert!(Options::try_parse_from([name, flag, "a", "b", "--fullscreen"]).is_err());
            let missing = Options::parse_from([name, flag, "no-tiles", "no-reference"]);
            assert!(missing.check_survey().is_some_and(|result| result.is_err()));
        }
    }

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
