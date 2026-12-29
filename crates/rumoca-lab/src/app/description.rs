//! Host bindings for the Modelica display form.
use egui::Color32;
use serde::{Deserialize, Serialize};
use std::sync::LazyLock;

mod generated {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/app/description/generated.rs"));
}
pub use self::generated::{DIALOG, THEMES};

pub struct Dialog {
    pub label: &'static str,
    pub width: f32,
    pub inset: f32,
    pub gap: f32,
    pub font_size: f32,
    pub target: f32,
    pub margin: f32,
    pub compact_width: f32,
    pub compact_height: f32,
    pub compact_inset: f32,
    pub compact_gap: f32,
    pub inline_width: f32,
    pub inline_label_width: f32,
    pub swatch_height: f32,
    pub action_width: f32,
}

pub struct Theme {
    pub value: &'static str,
    pub label: &'static str,
    pub canvas: Color32,
    pub panel: Color32,
    pub field: Color32,
    pub line: Color32,
    pub text: Color32,
    pub muted: Color32,
    pub accent: Color32,
    pub on_accent: Color32,
    pub highlight: Color32,
}

const fn rgb(hex: u32) -> Color32 {
    let [_, r, g, b] = hex.to_be_bytes();
    Color32::from_rgb(r, g, b)
}

pub struct OptionLabel {
    pub label: &'static str,
    pub value: &'static str,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Action {
    Reset,
    Cancel,
    Submit,
}

#[derive(Clone, Copy)]
pub enum Kind {
    Theme,
    Scale(&'static [OptionLabel]),
    Device(&'static [OptionLabel]),
    Stats,
    Action(Action),
}

pub struct Field {
    pub kind: Kind,
    pub label: &'static str,
    pub row: usize,
    pub key: &'static str,
    pub initial: &'static str,
}

pub static FIELDS: LazyLock<Vec<&'static Field>> = LazyLock::new(|| {
    let mut fields: Vec<_> = generated::FIELDS.iter().collect();
    fields.sort_by_key(|field| field.row);
    fields
});

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq, Eq)]
#[serde(default)]
pub struct Settings {
    pub theme: String,
    pub scale: String,
    pub device: String,
    pub stats: bool,
}

impl Default for Settings {
    fn default() -> Self {
        let mut settings = Self {
            theme: String::new(),
            scale: String::new(),
            device: String::new(),
            stats: false,
        };
        for field in generated::FIELDS {
            match field.kind {
                Kind::Theme => settings.theme = field.initial.into(),
                Kind::Scale(_) => settings.scale = field.initial.into(),
                Kind::Device(_) => settings.device = field.initial.into(),
                Kind::Stats => settings.stats = field.initial == "true",
                Kind::Action(_) => {}
            }
        }
        settings
    }
}

impl Settings {
    pub fn colors(&self) -> &'static Theme {
        THEMES
            .iter()
            .find(|t| t.value == self.theme)
            .unwrap_or(&THEMES[0])
    }
    pub fn factor(&self) -> f32 {
        self.scale.parse::<f32>().unwrap_or(100.) / 100.
    }
    pub fn supported(&self) -> bool {
        generated::FIELDS.iter().all(|f| match f.kind {
            Kind::Theme => THEMES.iter().any(|t| t.value == self.theme),
            Kind::Device(options) => options.iter().any(|opt| opt.value == self.device),
            Kind::Scale(options) => options.iter().any(|opt| opt.value == self.scale),
            _ => true,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn defaults_match_choices_and_saved_values() {
        let settings = Settings::default();
        assert!(settings.supported());
        let text = toml::to_string(&settings).unwrap();
        let mut saved: Settings = toml::from_str(&text).unwrap();
        assert_eq!(saved, settings);
        saved.theme = "unknown".into();
        assert!(!saved.supported());
    }
}
