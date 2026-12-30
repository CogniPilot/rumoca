use rumoca_lab::{
    actions::{Choice, ChoiceChange, Id, next_choice},
    appearance,
};
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, fs, io, path::PathBuf};

#[derive(Clone, Default, Deserialize, Serialize, PartialEq)]
#[serde(default)]
pub(super) struct Preferences {
    pins: BTreeMap<Id, bool>,
    values: BTreeMap<Id, String>,
    #[serde(skip)]
    trial_quality: Option<&'static str>,
    #[serde(skip)]
    forecast_clock: bool,
    sound: Option<bool>,
    voice: Option<bool>,
    stations: BTreeMap<String, (String, String)>,
    shuffle: bool,
    stats: Option<bool>,
    telemetry: Option<bool>,
    telemetry_fields: BTreeMap<Id, bool>,
}

fn location() -> Option<PathBuf> {
    Some(dirs::config_dir()?.join("rumoca").join("instruments.toml"))
}

impl Preferences {
    pub fn load() -> Self {
        let mut saved: Self = location()
            .and_then(|path| fs::read_to_string(path).ok())
            .and_then(|text| toml::from_str(&text).ok())
            .unwrap_or_default();
        let shared = appearance::load();
        for &(id, key) in appearance::FIELDS {
            if let Some(value) = shared.get(key).and_then(toml::Value::as_str) {
                saved.values.insert(id, value.to_owned());
            }
        }
        saved.restore_pairs();
        saved
    }

    fn resolve(&self, id: Id, edit: Option<&str>, peer: Option<Id>) -> ChoiceChange {
        let saved = self.values.get(&id).map(String::as_str);
        let partner = peer.map(|other| (self.value(other), other.widget().initial_value));
        id.widget().resolve_choice(saved, edit, partner)
    }

    fn restore_pairs(&mut self) {
        for &(first, second) in Id::SELECTOR_PAIRS {
            if let Some(choice) = self.resolve(second, None, Some(first)).selected
                && self.value(second) != choice.value
            {
                self.values.insert(second, choice.value.to_owned());
            }
        }
    }

    fn display_changes(&self, last: &Self) -> toml::Table {
        appearance::FIELDS
            .iter()
            .copied()
            .filter(|(id, _)| self.value(*id) != last.value(*id))
            .map(|(id, key)| (key.to_owned(), toml::Value::from(self.value(id))))
            .collect()
    }

    fn save(&self, last: &Self) -> io::Result<()> {
        appearance::update(self.display_changes(last))?;
        if let Some(path) = location()
            && let Some(parent) = path.parent()
        {
            fs::create_dir_all(parent)?;
            let mut file = tempfile::NamedTempFile::new_in(parent)?;
            use std::io::Write;
            let mut local = self.clone();
            for &(id, _) in appearance::FIELDS {
                local.values.remove(&id);
            }
            let text = toml::to_string(&local).map_err(io::Error::other)?;
            file.write_all(text.as_bytes())?;
            file.persist(path)?;
        }
        Ok(())
    }

    pub fn pinned(&self, id: Id) -> bool {
        id.widget()
            .display(false, true, None, self.pins.get(&id).copied())
            .pinned
    }

    pub fn shortcut(&self, id: Id, active: bool, available: bool) -> Option<&'static str> {
        let widget = id.widget();
        let display = widget.display(active, available, None, self.pins.get(&id).copied());
        display
            .visible_pin
            .then_some(display.active_label.unwrap_or(widget.shortcut))
    }

    pub fn switch_pin(&mut self, id: Id) {
        self.pins.insert(id, !self.pinned(id));
    }

    pub fn preview(&mut self, choice: Option<&'static Choice>) {
        self.trial_quality = choice.map(|q| q.value);
    }

    /// Follow the pinned file's UTC until the user explicitly changes the sky.
    pub fn use_forecast_clock(&mut self) {
        self.forecast_clock = true;
    }

    pub fn choice(&self, id: Id) -> Option<&'static Choice> {
        let widget = id.widget();
        if widget.choices.is_empty() {
            return None;
        }
        if id == Id::Sky && self.forecast_clock {
            return widget.choices.iter().find(|choice| choice.value == "clock");
        }
        if id == Id::Quality
            && let Some(value) = self.trial_quality
        {
            return widget.choices.iter().find(|choice| choice.value == value);
        }
        self.resolve(id, None, None).selected
    }

    /// Keep a selection when temporarily unavailable so the next vehicle can restore it.
    pub fn available_choice(
        &self,
        id: Id,
        available: impl Fn(&str) -> bool,
    ) -> Option<&'static Choice> {
        let choice = self.choice(id)?;
        if choice.access(available, None).offered {
            Some(choice)
        } else {
            self.resolve(id, None, None).fallback
        }
    }

    pub fn enabled(&self, id: Id, available: impl Fn(&str) -> bool) -> bool {
        id.widget().enabled_by.is_none_or(|owner| {
            let change = self.resolve(owner, None, None);
            change
                .selected
                .is_none_or(|choice| choice.access(available, change.fallback).enabled)
        })
    }

    pub fn value(&self, id: Id) -> &'static str {
        self.choice(id).map_or("", |choice| choice.value)
    }

    fn checked(id: Id, saved: Option<bool>) -> bool {
        id.widget().display(false, true, saved, None).checked
    }

    pub fn sound(&self) -> bool {
        Self::checked(Id::Sound, self.sound)
    }

    pub fn voice(&self) -> bool {
        Self::checked(Id::Voice, self.voice)
    }

    pub fn stats(&self) -> bool {
        Self::checked(Id::Stats, self.stats)
    }

    pub fn telemetry(&self) -> bool {
        Self::checked(Id::Telemetry, self.telemetry)
    }

    pub fn telemetry_field(&self, id: Id) -> bool {
        Self::checked(id, self.telemetry_fields.get(&id).copied())
    }

    pub fn toggle_telemetry_field(&mut self, id: Id) {
        self.telemetry_fields.insert(id, !self.telemetry_field(id));
    }

    pub fn toggle_stats(&mut self) {
        self.stats = Some(!self.stats());
    }

    pub fn toggle_telemetry(&mut self) {
        self.telemetry = Some(!self.telemetry());
    }

    pub fn restore_station(&self, scope: &str, player: &mut rumoca_lab::audio::music::MusicPlayer) {
        let saved = self.stations.get(scope);
        player.restore(
            saved.map(|s| s.0.as_str()),
            saved.map(|s| s.1.as_str()),
            self.shuffle,
        );
    }

    pub fn save_station(&mut self, scope: &str, player: &rumoca_lab::audio::music::MusicPlayer) {
        self.stations.insert(
            scope.to_owned(),
            (player.genre().to_owned(), player.current().file.clone()),
        );
        self.shuffle = player.shuffled();
    }

    pub fn toggle_voice(&mut self) {
        self.voice = Some(!self.voice());
    }

    pub fn toggle_sound(&mut self) {
        self.sound = Some(!self.sound());
    }

    pub fn select(&mut self, id: Id, value: &str) {
        let peer = Id::SELECTOR_PAIRS.iter().find_map(|&(a, b)| {
            if id == a {
                Some(b)
            } else {
                (id == b).then_some(a)
            }
        });
        let change = self.resolve(id, Some(value), peer);
        let Some(choice) = change.selected else {
            return;
        };
        if id == Id::Quality {
            self.trial_quality = None;
        }
        if id == Id::Sky {
            self.forecast_clock = false;
        }
        if let (Some(other), Some(replacement)) = (peer, change.replacement) {
            self.values.insert(other, replacement.value.to_owned());
        }
        self.values.insert(id, choice.value.to_owned());
    }

    pub fn advance(&mut self, id: Id) {
        self.advance_available(id, |_| true);
    }

    pub fn advance_available(&mut self, id: Id, available: impl Fn(&str) -> bool) {
        let choices = id.widget().choices;
        let Some(shown) = self.available_choice(id, &available) else {
            return;
        };
        let Some(current) = choices.iter().position(|c| c.value == shown.value) else {
            return;
        };
        if let Some(next) = (0..choices.len())
            .filter_map(|skipped| next_choice(current, choices.len(), skipped))
            .map(|index| &choices[index])
            .find(|c| c.access(&available, None).offered)
        {
            self.select(id, next.value);
        }
    }
}

pub(super) fn persist(
    picker: bevy::prelude::Res<super::Picker>,
    mut last: bevy::prelude::Local<Option<Preferences>>,
) {
    use bevy::prelude::DetectChanges;
    if !picker.is_changed() || picker.tuning.active() {
        return;
    }
    let preferences = &picker.overlay.preferences;
    if last.as_ref() == Some(preferences) {
        return;
    }
    if let Some(saved) = last.as_ref()
        && let Err(error) = preferences.save(saved)
    {
        bevy::log::warn!("Cannot save HUD preferences: {error}");
    }
    *last = Some(preferences.clone());
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_edited_display_options_overwrite_shared_settings() {
        let last = Preferences::default();
        let mut next = last.clone();
        next.advance(Id::Volume);
        assert!(next.display_changes(&last).is_empty());
        next.advance(Id::Theme);
        let changes = next.display_changes(&last);
        assert_eq!(changes.len(), 1);
        assert_eq!(changes["theme"].as_str(), Some(next.value(Id::Theme)));
    }
    #[test]
    fn restore_uses_the_current_widget_defaults() {
        let mut saved: Preferences =
            toml::from_str(r#"values = { quality = "obsolete" }"#).unwrap();
        assert_eq!(saved.value(Id::Quality), "balanced");
        assert!(saved.sound());
        assert_eq!(saved.value(Id::Volume), "50");
        saved.toggle_sound();
        saved.advance(Id::Volume);
        saved.switch_pin(Id::Map);
        saved.advance(Id::Sky);
        let text = toml::to_string(&saved).unwrap();
        let restored: Preferences = toml::from_str(&text).unwrap();
        assert_eq!(restored.value(Id::Sky), "sunset");
        assert_ne!(restored.pinned(Id::Map), Id::Map.widget().pinned);
        assert_eq!(restored.pinned(Id::Pause), Id::Pause.widget().pinned);
        assert!(!restored.sound());
        assert_eq!(restored.value(Id::Volume), "75");
    }

    #[test]
    fn paired_selectors_swap_both_ways_and_repair_collisions_on_restore() {
        let mut saved = Preferences::default();
        let (own, wing) = (Id::OwnVoice, Id::WingVoice);
        let before = (saved.value(own), saved.value(wing));
        assert_ne!(before.0, before.1);
        saved.select(wing, before.0);
        assert_eq!((saved.value(own), saved.value(wing)), (before.1, before.0));
        saved.select(own, before.0);
        assert_eq!((saved.value(own), saved.value(wing)), before);
        for choice in own.widget().choices {
            saved.values.insert(own, choice.value.to_owned());
            saved.values.insert(wing, choice.value.to_owned());
            saved.restore_pairs();
            assert_eq!(saved.value(own), choice.value);
            assert_ne!(saved.value(wing), choice.value);
        }
    }

    #[test]
    fn unavailable_speech_uses_recordings_and_disables_voice_selection() {
        let mut prefs = Preferences::default();
        let id = Id::SpeechMode;
        prefs.select(id, "cpu");
        for voice in [Id::OwnVoice, Id::WingVoice] {
            assert!(!prefs.enabled(voice, |_| false));
            assert!(prefs.enabled(voice, |s| s == "liveSpeech"));
        }
        assert_eq!(
            prefs.available_choice(id, |_| false).unwrap().value,
            "recorded"
        );
        assert_eq!(prefs.value(id), "cpu");
        prefs.select(id, "invalid");
        assert_eq!(prefs.value(id), "cpu");
        prefs.select(id, "off");
        assert!(!prefs.enabled(Id::WingVoice, |_| true));
    }

    #[test]
    fn restored_switches_follow_the_widget_and_stats_share_one_action() {
        let mut prefs = Preferences::default();
        prefs.toggle_voice();
        let text = toml::to_string(&prefs).unwrap();
        let saved: Preferences = toml::from_str(&text).unwrap();
        assert!(!saved.voice());
        assert!(saved.sound());
        assert_eq!(Id::GraphicsStats.action(), Id::Stats);
        assert!(!Id::Stats.widget().reveal_header);
        assert!(!Id::Sound.widget().reveal_header);
        let old: Preferences = toml::from_str("stats = true\ntelemetry = false").unwrap();
        assert!(old.stats());
        assert!(!old.telemetry());
        assert!(old.telemetry_field(Id::TelemetryPosition));
        assert!(!old.telemetry_field(Id::TelemetryMotors));
        prefs.toggle_telemetry_field(Id::TelemetryPosition);
        prefs.toggle_telemetry_field(Id::TelemetryMotors);
        let restored: Preferences = toml::from_str(&toml::to_string(&prefs).unwrap()).unwrap();
        assert!(!restored.telemetry_field(Id::TelemetryPosition));
        assert!(restored.telemetry_field(Id::TelemetryMotors));
        assert!(!restored.telemetry());
    }

    #[test]
    fn unavailable_wave_choice_falls_back_until_the_user_changes_it() {
        let mut prefs = Preferences::default();
        let id = Id::WaveLayer;
        prefs.select(id, "pontoons");
        assert_eq!(
            prefs.available_choice(id, |_| false).unwrap().value,
            "surface"
        );
        assert_eq!(
            prefs
                .available_choice(id, |s| s == "pontoons")
                .unwrap()
                .value,
            "pontoons"
        );
        prefs.advance_available(id, |_| false);
        assert_eq!(prefs.value(id), "wind");
        prefs.advance_available(id, |_| false);
        assert_eq!(prefs.value(id), "swell");
    }
}
