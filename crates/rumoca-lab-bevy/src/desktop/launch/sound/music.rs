//! Map the Modelica radio controls and physical tape deck to the same station.
use super::super::{Catalog, Picker, overlay::Display, preferences::Preferences};
use rumoca_lab::{
    actions::Id,
    audio::{
        music::MusicPlayer,
        playback::{Playback, Status},
    },
    chart::RADIO_GENRES,
    deck::cassette_pose,
};
use std::{
    fs,
    path::{Path, PathBuf},
    time::{Instant, SystemTime, UNIX_EPOCH},
};

pub(in crate::launch) struct Station {
    pub player: MusicPlayer,
    directory: PathBuf,
    scope: String,
    pressed: Instant,
    pub failed: bool,
}

impl Station {
    fn load(directory: PathBuf, world: &str, preferences: &Preferences) -> Option<Self> {
        let json = fs::read_to_string(directory.join("index.json")).ok()?;
        let seed = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .subsec_nanos();
        let mut player = MusicPlayer::from_json(&json, world, seed).ok()?;
        if !player
            .list()
            .any(|track| directory.join(&track.file).is_file())
        {
            return None;
        }
        let scope = if RADIO_GENRES.iter().any(|(model, _)| *model == world) {
            world
        } else {
            "default"
        }
        .to_string();
        preferences.restore_station(&scope, &mut player);
        Some(Self {
            player,
            directory,
            scope,
            pressed: Instant::now(),
            failed: false,
        })
    }

    fn find(
        root: &Path,
        library: Option<&Path>,
        world: &str,
        entity: &str,
        preferences: &Preferences,
    ) -> Option<Self> {
        let packs = root.join("modelica/packs");
        let mut names = Vec::new();
        for model in [world, entity] {
            if let Some((name, _)) = rumoca_core::split_first_top_level(model)
                && name != "RumPakStd"
                && !name.is_empty()
                && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
                && !names.contains(&name)
            {
                names.push(name);
            }
        }
        names.push("RumPakStd");
        for name in names {
            for path in library.into_iter().chain([packs.as_path()]) {
                let audio = path.join(name).join("Resources/Audio");
                if let Some(station) = Self::load(audio, world, preferences) {
                    return Some(station);
                }
            }
        }
        None
    }

    pub fn genre(&self) -> &str {
        match self.player.genre() {
            "" => "All genres",
            genre => genre,
        }
    }

    pub fn pose(&self, playback: Option<&Playback>, audible: bool, pressed: usize) -> [f32; 8] {
        let (time, duration) = playback.map_or((0., 0.), Playback::position);
        let running = audible && self.player.playing() && time > 0.;
        cassette_pose([
            time.into(),
            duration.into(),
            u8::from(running).into(),
            self.player.button().into(),
            self.pressed.elapsed().as_secs_f64(),
            pressed as f64,
        ])
    }
}

impl Picker {
    pub(in crate::launch) fn load_station(&mut self, catalog: &Catalog) {
        let world = &catalog.worlds[self.world].model;
        let entity = &catalog.entities[self.entity].model;
        let d = &mut self.overlay;
        d.station = Station::find(
            &catalog.host.root,
            catalog.host.modelica.as_deref(),
            world,
            entity,
            &d.preferences,
        );
        d.station_checked = true;
    }
}

impl Display {
    pub(in crate::launch) fn music_control(&mut self, id: Id) {
        let key = matches!(id, Id::RadioPlay | Id::PreviousTrack | Id::NextTrack);
        self.station_action(key, |p| p.action(id, None));
    }

    pub(in crate::launch) fn transport(&mut self, button: u8) {
        if button == 0 {
            if self.station.is_some() {
                self.toggle(Id::Radio);
            }
        } else {
            self.station_action(true, |p| p.transport(button));
        }
    }

    fn station_action(&mut self, key: bool, action: impl FnOnce(&mut MusicPlayer) -> bool) {
        if let Some(station) = &mut self.station
            && action(&mut station.player)
        {
            self.preferences
                .save_station(&station.scope, &station.player);
            if key {
                station.pressed = Instant::now();
            }
            station.failed = false;
        }
    }

    pub(in crate::launch) fn music_update(
        &self,
        music: &mut Playback,
        audible: bool,
        duck: bool,
    ) -> Status {
        let Some(station) = &self.station else {
            music.cancel();
            return Status::Paused;
        };
        let volume = self
            .preferences
            .value(Id::MusicVolume)
            .parse()
            .unwrap_or_default();
        let gain = station.player.gain(volume, duck);
        music.update(&station.player, &station.directory, audible, gain)
    }

    pub(in crate::launch) fn music_error(&mut self) {
        if let Some(station) = &mut self.station {
            station.failed = true;
            station.player.fail();
        }
    }
}

#[cfg(test)]
mod tests;
