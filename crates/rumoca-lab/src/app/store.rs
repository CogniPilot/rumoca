use super::description::Settings;
use crate::appearance;

pub fn load() -> Option<Settings> {
    appearance::load().try_into().ok()
}

pub fn save(previous: &Settings, next: &Settings) -> std::io::Result<()> {
    let mut changes = toml::Table::try_from(next).map_err(std::io::Error::other)?;
    let before = toml::Table::try_from(previous).map_err(std::io::Error::other)?;
    changes.retain(|key, value| before.get(key) != Some(value));
    appearance::update(changes)
}
