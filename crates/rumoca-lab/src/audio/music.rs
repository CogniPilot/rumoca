//! Music library and transport shared by device and browser audio sinks.
//! Host adapters supply a local library index and consume playback changes.
use crate::{actions::Id, chart::RADIO_GENRES};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

#[cfg(all(target_arch = "wasm32", feature = "scene"))]
mod browser;
#[cfg(test)]
mod tests;

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(default)]
pub struct Track {
    pub file: String,
    pub title: String,
    pub genre: String,
    pub artist: String,
    pub license: String,
    pub source: String,
    pub changes: String,
}

impl Track {
    fn music(&self) -> bool {
        let stem = self
            .file
            .strip_prefix("Music/")
            .and_then(|s| s.strip_suffix(".opus"));
        !self.genre.is_empty()
            && stem.is_some_and(|name| {
                !name.is_empty()
                    && name
                        .bytes()
                        .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'-' | b'_'))
            })
    }
}

#[derive(Clone, Debug)]
pub struct MusicPlayer {
    tracks: Vec<Track>,
    genres: Vec<String>,
    preset: usize,
    genre: usize,
    list: Vec<usize>,
    order: Vec<usize>,
    cursor: usize,
    seed: u32,
    shuffled: bool,
    playing: bool,
    revision: u32,
    button: u8,
}

impl MusicPlayer {
    pub fn from_json(json: &str, world: &str, seed: u32) -> Result<Self, String> {
        let mut tracks: Vec<Track> = serde_json::from_str(json).map_err(|e| e.to_string())?;
        tracks.retain(Track::music);
        if tracks.is_empty() {
            return Err("No music in this library.".into());
        }
        let mut files = BTreeSet::new();
        if tracks.iter().any(|t| !files.insert(&t.file)) {
            return Err("Duplicate music file in library.".into());
        }
        let genres: BTreeSet<_> = tracks.iter().map(|t| t.genre.clone()).collect();
        let genres: Vec<_> = std::iter::once(String::new()).chain(genres).collect();
        let preset = RADIO_GENRES
            .iter()
            .find(|(model, _)| *model == world)
            .and_then(|(_, name)| genres.iter().position(|g| g == name))
            .unwrap_or(0);
        let mut player = Self {
            tracks,
            genres,
            preset,
            genre: preset,
            list: vec![],
            order: vec![],
            cursor: 0,
            seed,
            shuffled: false,
            playing: false,
            revision: 0,
            button: 0,
        };
        player.select(preset, None);
        Ok(player)
    }

    pub fn current(&self) -> &Track {
        &self.tracks[self.order[self.cursor]]
    }
    pub fn genre(&self) -> &str {
        &self.genres[self.genre]
    }
    pub fn genres(&self) -> &[String] {
        &self.genres
    }
    pub fn list(&self) -> impl Iterator<Item = &Track> {
        self.list.iter().map(|&index| &self.tracks[index])
    }
    pub fn playing(&self) -> bool {
        self.playing
    }
    pub fn shuffled(&self) -> bool {
        self.shuffled
    }
    /// A new revision seeks to the beginning even for a one-track station.
    pub fn revision(&self) -> u32 {
        self.revision
    }
    pub fn button(&self) -> u8 {
        self.button
    }
    pub fn gain(&self, volume: f32, ducked: bool) -> f32 {
        volume.clamp(0., 100.) * 0.01 * if ducked { 0.16 } else { 1. }
    }

    pub fn restore(&mut self, genre: Option<&str>, file: Option<&str>, shuffle: bool) {
        self.shuffled = shuffle;
        let station = self
            .genres
            .iter()
            .position(|g| Some(g.as_str()) == genre)
            .unwrap_or(self.preset);
        self.select(station, file);
    }

    pub fn reset(&mut self) {
        self.fail();
        self.restore(None, None, false);
        self.rewind();
    }

    pub fn fail(&mut self) {
        self.playing = false;
        self.button = 0;
    }

    fn rewind(&mut self) {
        self.revision = self.revision.wrapping_add(1);
    }

    fn select(&mut self, genre: usize, file: Option<&str>) {
        let prior = self.order.get(self.cursor).copied();
        self.genre = genre;
        self.list.clear();
        for (i, t) in self.tracks.iter().enumerate() {
            if genre == 0 || t.genre == self.genres[genre] {
                self.list.push(i);
            }
        }
        let selected = file
            .and_then(|file| {
                self.list
                    .iter()
                    .copied()
                    .find(|&i| self.tracks[i].file == file)
            })
            .unwrap_or(self.list[0]);
        if prior != Some(selected) {
            self.rewind();
        }
        self.reorder(selected);
    }

    fn reorder(&mut self, selected: usize) {
        self.order.clone_from(&self.list);
        self.cursor = self
            .order
            .iter()
            .position(|&i| i == selected)
            .expect("track in station");
        if !self.shuffled {
            return;
        }
        // Keep the playing track at the head of each shuffled cycle.
        self.order.swap(self.cursor, 0);
        self.cursor = 0;
        for i in (2..self.order.len()).rev() {
            self.seed = self
                .seed
                .wrapping_mul(1_664_525)
                .wrapping_add(1_013_904_223);
            let j = 1 + ((u64::from(self.seed) * i as u64) >> 32) as usize;
            self.order.swap(i, j);
        }
    }

    fn advance(&mut self, forward: bool) {
        let n = self.order.len();
        if forward && self.shuffled && self.cursor + 1 == n {
            self.reorder(self.order[self.cursor]);
        }
        self.cursor = (self.cursor + if forward { 1 } else { n - 1 }) % n;
        self.rewind();
    }

    /// The same control can be a selector in a menu or a cycle button on a panel.
    pub fn action(&mut self, id: Id, value: Option<&str>) -> bool {
        match id {
            Id::RadioGenre => {
                let next = match value {
                    Some(name) => match self.genres.iter().position(|g| g == name) {
                        Some(genre) => genre,
                        None => return false,
                    },
                    None => (self.genre + 1) % self.genres.len(),
                };
                self.select(next, Some(&self.current().file.clone()));
            }
            Id::RadioTrack => {
                if let Some(file) = value {
                    if !self.list().any(|t| t.file == file) {
                        return false;
                    }
                    self.select(self.genre, Some(file));
                } else {
                    self.advance(true);
                }
            }
            Id::RadioPlay => return self.transport(if self.playing { 5 } else { 2 }),
            Id::PreviousTrack => return self.transport(1),
            Id::NextTrack => return self.transport(3),
            Id::Shuffle => {
                self.shuffled = !self.shuffled;
                self.reorder(self.order[self.cursor]);
            }
            _ => return false,
        }
        true
    }

    /// Tape controls follow the key numbers published by the deck.
    pub fn transport(&mut self, button: u8) -> bool {
        match button {
            1 | 3 => self.advance(button == 3),
            2 if !self.playing => self.playing = true,
            4 => {
                self.playing = false;
                self.rewind();
            }
            5 if self.playing => self.playing = false,
            5 if self.button == 5 => return self.transport(2),
            2 | 5 => return false,
            _ => return false,
        }
        self.button = button;
        true
    }
}
