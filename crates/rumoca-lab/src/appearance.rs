//! Shared display preferences for standalone and embedded simulation viewers.
//! Hosts update just the fields changed by a user, preserving other settings.
use crate::actions::Id;
use std::io;
use toml::{Table, Value};

pub const FIELDS: &[(Id, &str)] = Id::SHARED_PREFERENCES;

fn normalize(mut fields: Table) -> Table {
    for &(id, key) in FIELDS {
        let value = fields.get(key).and_then(Value::as_str);
        if !id.widget().choices.iter().any(|c| Some(c.value) == value) {
            fields.remove(key);
        }
    }
    fields
}

pub fn load() -> Table {
    normalize(storage::read().unwrap_or_default())
}

pub fn update(changes: Table) -> io::Result<()> {
    if changes.is_empty() {
        return Ok(());
    }
    let mut fields = storage::read()?;
    fields.extend(changes);
    storage::write(&normalize(fields))
}

#[cfg(not(target_arch = "wasm32"))]
mod storage {
    use super::*;
    use std::{fs, io::Write, path::PathBuf};

    fn path() -> io::Result<PathBuf> {
        dirs::config_dir()
            .map(|p| p.join("rumoca/display.toml"))
            .ok_or_else(|| io::Error::other("No configuration directory"))
    }

    pub fn read() -> io::Result<Table> {
        match fs::read_to_string(path()?) {
            Ok(text) => Ok(text.parse().unwrap_or_default()),
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(Table::new()),
            Err(e) => Err(e),
        }
    }

    pub fn write(fields: &Table) -> io::Result<()> {
        let path = path()?;
        let parent = path
            .parent()
            .ok_or_else(|| io::Error::other("Invalid settings path"))?;
        fs::create_dir_all(parent)?;
        let mut file = tempfile::NamedTempFile::new_in(parent)?;
        file.write_all(
            toml::to_string(fields)
                .map_err(io::Error::other)?
                .as_bytes(),
        )?;
        file.persist(path)?;
        Ok(())
    }
}

#[cfg(target_arch = "wasm32")]
mod storage {
    use super::*;
    const DOC: &str = "rumoca.display.toml";

    fn unavailable() -> io::Error {
        io::Error::other("Browser preferences unavailable")
    }

    fn storage() -> io::Result<web_sys::Storage> {
        web_sys::window()
            .and_then(|w| w.local_storage().ok().flatten())
            .ok_or_else(unavailable)
    }

    pub fn read() -> io::Result<Table> {
        let store = storage()?;
        let mut fields: Table = store
            .get_item(DOC)
            .map_err(|_| unavailable())?
            .and_then(|s| s.parse().ok())
            .unwrap_or_default();
        for &(_, key) in FIELDS {
            if let Some(v) = store
                .get_item(&format!("rumoca.gui.{key}"))
                .map_err(|_| unavailable())?
            {
                fields.insert(key.into(), Value::String(v));
            }
        }
        Ok(fields)
    }

    pub fn write(fields: &Table) -> io::Result<()> {
        let store = storage()?;
        let mut local = fields.clone();
        for &(_, key) in FIELDS {
            if let Some(Value::String(v)) = local.remove(key) {
                store
                    .set_item(&format!("rumoca.gui.{key}"), &v)
                    .map_err(|_| unavailable())?;
            }
        }
        store
            .set_item(DOC, &toml::to_string(&local).map_err(io::Error::other)?)
            .map_err(|_| unavailable())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn obsolete_values_fall_back_independently() {
        let mut fields = Table::new();
        fields.insert("theme".into(), "daylight".into());
        fields.insert("scale".into(), "obsolete".into());
        fields.insert("stats".into(), true.into());
        let clean = normalize(fields);
        assert_eq!(clean["theme"].as_str(), Some("daylight"));
        assert!(!clean.contains_key("scale"));
        assert_eq!(clean["stats"].as_bool(), Some(true));
    }
}
