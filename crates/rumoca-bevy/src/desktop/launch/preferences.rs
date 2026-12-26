use rumoca_view::actions::{Choice, Id};
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, fs, io, path::PathBuf};

#[derive(Clone, Default, Deserialize, Serialize, PartialEq)]
#[serde(default)]
pub(super) struct Preferences {
    pins: BTreeMap<Id, bool>,
    values: BTreeMap<Id, String>,
    pub stats: bool,
    pub telemetry: bool,
}

fn location() -> Option<PathBuf> {
    Some(dirs::config_dir()?.join("rumoca").join("instruments.toml"))
}

impl Preferences {
    pub fn load() -> Self {
        let Some(text) = location().and_then(|path| fs::read_to_string(path).ok()) else {
            return Self::default();
        };
        toml::from_str(&text).unwrap_or_default()
    }

    pub fn save(&self) -> io::Result<()> {
        if let Some(path) = location()
            && let Some(parent) = path.parent()
        {
            fs::create_dir_all(parent)?;
            let mut file = tempfile::NamedTempFile::new_in(parent)?;
            use std::io::Write;
            let text = toml::to_string(self).map_err(io::Error::other)?;
            file.write_all(text.as_bytes())?;
            file.persist(path)?;
        }
        Ok(())
    }

    pub fn pinned(&self, id: Id) -> bool {
        self.pins.get(&id).copied().unwrap_or(id.widget().pinned)
    }

    pub fn switch_pin(&mut self, id: Id) {
        self.pins.insert(id, !self.pinned(id));
    }

    pub fn choice(&self, id: Id) -> Option<&'static Choice> {
        let widget = id.widget();
        let find = |value: &str| widget.choices.iter().find(|choice| choice.value == value);
        self.values
            .get(&id)
            .and_then(|v| find(v))
            .or_else(|| find(widget.initial_value))
    }

    pub fn value(&self, id: Id) -> &'static str {
        self.choice(id).map_or("", |choice| choice.value)
    }

    pub fn advance(&mut self, id: Id) {
        let choices = id.widget().choices;
        let current = choices.iter().position(|c| c.value == self.value(id));
        if let Some(index) = current {
            self.values
                .insert(id, choices[(index + 1) % choices.len()].value.to_owned());
        }
    }
}

pub(super) fn persist(
    picker: bevy::prelude::Res<super::Picker>,
    mut last: bevy::prelude::Local<Option<Preferences>>,
) {
    use bevy::prelude::DetectChanges;
    if !picker.is_changed() {
        return;
    }
    let preferences = &picker.overlay.preferences;
    if last.as_ref() == Some(preferences) {
        return;
    }
    if last.is_some()
        && let Err(error) = preferences.save()
    {
        bevy::log::warn!("Cannot save HUD preferences: {error}");
    }
    *last = Some(preferences.clone());
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn restore_uses_the_current_widget_defaults() {
        let mut saved: Preferences =
            toml::from_str(r#"values = { quality = "obsolete" }"#).unwrap();
        assert_eq!(saved.value(Id::Quality), "balanced");
        saved.switch_pin(Id::Map);
        saved.advance(Id::Sky);
        let text = toml::to_string(&saved).unwrap();
        let restored: Preferences = toml::from_str(&text).unwrap();
        assert_eq!(restored.value(Id::Sky), "sunset");
        assert!(!restored.pinned(Id::Map));
        assert!(restored.pinned(Id::Pause));
    }
}
