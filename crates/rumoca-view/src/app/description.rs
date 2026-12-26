use egui::Color32;
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, sync::LazyLock};

pub const DISPLAY: &str = include_str!("../../../../packages/sim/viewer/gui-display.json");

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Dialog {
    pub label: String,
    pub width: f32,
    pub inset: f32,
    pub gap: f32,
    pub font_size: f32,
    pub target: f32,
}
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Theme {
    pub value: String,
    pub label: String,
    pub canvas: Ink,
    pub panel: Ink,
    pub field: Ink,
    pub line: Ink,
    pub text: Ink,
    pub muted: Ink,
    pub accent: Ink,
    pub on_accent: Ink,
    pub highlight: Ink,
}
pub type Ink = Color32;
#[derive(Deserialize)]
pub struct OptionLabel {
    pub label: String,
    pub value: String,
}
#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Selector<T> {
    pub label: String,
    pub initial_value: String,
    pub choices: Vec<T>,
}
#[derive(Deserialize)]
pub struct Action {
    pub label: String,
    pub role: String,
    pub row: u16,
}
pub struct Form {
    pub dialog: Dialog,
    pub theme: Selector<Theme>,
    pub scale: Selector<OptionLabel>,
    pub device: Selector<OptionLabel>,
    pub stats: Action,
    pub actions: Vec<Action>,
    pub defaults: Settings,
}

#[derive(Clone, Debug, Serialize, Deserialize, PartialEq, Eq)]
pub struct Settings {
    pub theme: String,
    pub scale: String,
    #[serde(default = "automatic")]
    pub device: String,
    pub stats: bool,
}

fn automatic() -> String {
    "auto".into()
}
impl Settings {
    pub fn colors(&self) -> &'static Theme {
        FORM.theme
            .choices
            .iter()
            .find(|t| t.value == self.theme)
            .expect("validated display theme")
    }
    pub fn factor(&self) -> f32 {
        self.scale.parse::<f32>().unwrap_or(100.) / 100.
    }
    pub fn supported(&self) -> bool {
        FORM.theme.choices.iter().any(|t| t.value == self.theme)
            && FORM.device.choices.iter().any(|s| s.value == self.device)
            && FORM.scale.choices.iter().any(|s| s.value == self.scale)
    }
}
pub static FORM: LazyLock<Form> = LazyLock::new(|| load().expect("Rumoca.GUI.DisplayOptions"));
fn load() -> Result<Form, serde_json::Error> {
    use serde_json::{Value, from_value};
    let mut map: BTreeMap<String, Value> = serde_json::from_str(DISPLAY)?;
    for choice in map.get_mut("theme").unwrap()["choices"]
        .as_array_mut()
        .unwrap()
    {
        for field in choice.as_object_mut().unwrap().values_mut() {
            if let Some(hex) = field.as_str().and_then(|s| s.strip_prefix('#')) {
                let rgb = u32::from_str_radix(hex, 16).expect("theme RGB");
                *field = serde_json::json!([rgb >> 16, (rgb >> 8) & 255, rgb & 255, 255]);
            }
        }
    }
    let dialog = from_value(map.remove("display").unwrap())?;
    let theme: Selector<Theme> = from_value(map.remove("theme").unwrap())?;
    let scale: Selector<OptionLabel> = from_value(map.remove("scale").unwrap())?;
    let device: Selector<OptionLabel> = from_value(map.remove("device").unwrap())?;
    let stats = map.remove("stats").unwrap();
    let defaults = Settings {
        device: device.initial_value.clone(),
        theme: theme.initial_value.clone(),
        scale: scale.initial_value.clone(),
        stats: stats["initialValue"] == "true",
    };
    let mut actions: Vec<Action> = map
        .into_values()
        .map(from_value)
        .collect::<Result<_, _>>()?;
    actions.sort_by_key(|a| {
        (
            a.row,
            match a.role.as_str() {
                "reset" => 0,
                "cancel" => 1,
                _ => 2,
            },
        )
    });
    Ok(Form {
        dialog,
        theme,
        scale,
        device,
        stats: from_value(stats)?,
        actions,
        defaults,
    })
}
