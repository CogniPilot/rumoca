//! Control legend and touch targets for the connected commands.
use super::{Gesture, Key, Panel};
use serde::Serialize;

#[derive(Serialize, Clone)]
pub struct Shortcut {
    pub label: String,
    pub buttons: Vec<Chord>,
}

#[derive(Serialize, Clone, PartialEq, Eq)]
pub struct Chord {
    pub label: String,
    pub keys: Vec<String>,
}

impl Chord {
    fn new(key: &Key, shift: bool) -> Self {
        let mut keys = Vec::new();
        let mut label = String::new();
        if shift {
            keys.push("ShiftLeft".into());
            label.push_str("Shift+");
        }
        keys.push(key.0.clone());
        label.push_str(key.label());
        Self { label, keys }
    }
}

impl Panel {
    pub fn shortcuts(&self) -> Vec<Shortcut> {
        let mut rows: Vec<Shortcut> = Vec::new();
        for control in &self.controls {
            let shift = matches!(control.gesture, Gesture::Trim);
            let buttons: Vec<_> = [&control.key, &control.negative_key]
                .into_iter()
                .filter(|key| !key.0.is_empty())
                .map(|key| Chord::new(key, shift))
                .collect();
            if let Some(row) = rows.iter_mut().find(|row| row.buttons == buttons) {
                row.label.push_str(" + ");
                row.label.push_str(&control.label.to_lowercase());
            } else {
                rows.push(Shortcut {
                    label: control.label.clone(),
                    buttons,
                });
            }
            if !control.latch.0.is_empty() {
                rows.push(Shortcut {
                    label: format!("Lock {}", control.label.to_lowercase()),
                    buttons: vec![Chord::new(&control.latch, false)],
                });
            }
        }
        let home = Key("Home".into());
        if self
            .controls
            .iter()
            .any(|c| matches!(c.gesture, Gesture::Trim))
        {
            rows.push(Shortcut {
                label: "Reset trim".into(),
                buttons: vec![Chord::new(&home, true)],
            });
        }
        rows.push(Shortcut {
            label: "Restart".into(),
            buttons: vec![Chord::new(&home, false)],
        });
        rows
    }

    pub fn help(&self) -> String {
        self.shortcuts()
            .into_iter()
            .map(|row| {
                let keys = row
                    .buttons
                    .iter()
                    .map(|button| button.label.as_str())
                    .collect::<Vec<_>>()
                    .join(" / ");
                format!("{keys}   {}", row.label)
            })
            .collect::<Vec<_>>()
            .join("\n")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn commands_are_checked_against_the_actual_scenario() {
        let bytes = include_bytes!("../../../packages/sim/viewer/gui-f16.json");
        let mut panel = Panel::from_json(bytes).unwrap();
        let inputs = panel
            .inputs()
            .into_iter()
            .map(|(id, _)| id)
            .filter(|id| id != "towerRequest")
            .collect::<Vec<_>>();
        assert!(panel.help().contains("Tower"));
        panel.connect(&inputs).unwrap();
        assert!(!panel.help().contains("Tower"));
        assert!(!panel.keys().any(|k| k == "KeyT"));
        assert!(
            panel
                .shortcuts()
                .iter()
                .flat_map(|row| &row.buttons)
                .any(|b| b.keys == ["ShiftLeft", "ArrowUp"] && b.label == "Shift+Up")
        );
        assert!(panel.help().contains("Space   Wheel brakes + speed brakes"));
        assert_eq!(panel.help().matches("Space").count(), 1);
        assert!(panel.connect(&[]).is_err());
    }
}
