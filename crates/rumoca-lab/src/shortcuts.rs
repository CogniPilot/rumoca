//! Control legend and touch targets for the connected commands.
use super::{Gesture, Key, Panel};
use serde::{Deserialize, Serialize};

#[derive(Deserialize, Serialize, Clone)]
pub struct Shortcut {
    #[serde(default)]
    pub id: String,
    pub label: String,
    pub buttons: Vec<Chord>,
}

#[derive(Deserialize, Serialize, Clone, PartialEq, Eq)]
pub struct Chord {
    pub label: String,
    pub keys: Vec<String>,
    #[serde(default)]
    pub pad: String,
}

impl Chord {
    fn new(key: &Key, shift: bool, alternate: &Key) -> Self {
        let mut keys = Vec::new();
        let mut label = String::new();
        if shift || key.shifted() {
            keys.push("ShiftLeft".into());
            label.push_str("Shift+");
        }
        keys.push(key.code().to_owned());
        label.push_str(key.label());
        let pad = match super::gamepad::label(alternate.0) {
            Some(name) if shift && key.0 != "Home" => format!("D-pad ↓ + {name}"),
            Some(name) => name.to_owned(),
            None => String::new(),
        };
        Self { label, keys, pad }
    }
}

impl Panel {
    pub fn shortcuts(&self) -> Vec<Shortcut> {
        self.shortcuts_with(self.active_transmitter())
    }

    pub(crate) fn shortcuts_with(
        &self,
        transmitter: Option<crate::gamepad::Transmitter>,
    ) -> Vec<Shortcut> {
        let mut rows: Vec<Shortcut> = Vec::new();
        for control in &self.controls {
            let shift = matches!(control.gesture, Gesture::Trim);
            let [positive, negative] = control.keys_for(transmitter);
            let mut buttons: Vec<_> = [
                (&positive, &control.alternate),
                (&negative, &control.negative_alternate),
            ]
            .into_iter()
            .filter(|(key, _)| !key.0.is_empty())
            .map(|(key, pad)| Chord::new(key, shift, pad))
            .collect();
            if matches!(control.gesture, Gesture::Select)
                && let Some(pad) = super::gamepad::label(control.negative_alternate.0)
                && let Some(button) = buttons.first_mut()
            {
                button.pad.push_str(" / ");
                button.pad.push_str(pad);
            }
            let face = crate::actions::ControlFace::new(
                matches!(control.gesture, Gesture::Axis),
                matches!(control.gesture, Gesture::Lever | Gesture::Ramp),
                control.positive_left,
            );
            if face.reverse_keys {
                buttons.reverse();
            }
            if let Some(row) = rows.iter_mut().find(|row| row.buttons == buttons) {
                row.label.push_str(" + ");
                row.label.push_str(&control.label.to_lowercase());
            } else {
                rows.push(Shortcut {
                    id: control.id.to_owned(),
                    label: control.label.to_owned(),
                    buttons,
                });
            }
            if !control.latch.0.is_empty() {
                rows.push(Shortcut {
                    id: String::new(),
                    label: if control.latch_label.is_empty() {
                        control.label.to_owned()
                    } else {
                        control.latch_label.to_owned()
                    },
                    buttons: vec![Chord::new(&control.latch, false, &control.pad_latch)],
                });
            }
        }
        let home = Key("Home");
        if self
            .controls
            .iter()
            .any(|c| matches!(c.gesture, Gesture::Trim))
        {
            rows.push(Shortcut {
                id: String::new(),
                label: crate::actions::LEGEND.reset_trim.into(),
                buttons: vec![Chord::new(&home, true, &Key("PadRightStick"))],
            });
        }
        rows.push(Shortcut {
            id: String::new(),
            label: "Restart".into(),
            buttons: vec![Chord::new(&home, false, &Key(""))],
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
    fn rdd2_chord_and_selector_match_the_connected_flight_model() {
        let mut panel = Panel::for_entity("Rdd2").unwrap();
        let codes: Vec<_> = panel.keys().collect();
        assert!(!codes.contains(&"Shift+KeyC"));
        for code in [
            "ShiftLeft",
            "ShiftRight",
            "KeyC",
            "PadStart",
            "PadUp",
            "PadDown",
            "ArrowUp",
        ] {
            assert!(codes.contains(&code));
        }
        let rows = panel.shortcuts();
        let arm = &rows.iter().find(|row| row.id == "arm").unwrap().buttons[0];
        assert_eq!(arm.label, "Shift+C");
        assert_eq!(arm.keys, ["ShiftLeft", "KeyC"]);
        assert_eq!(arm.pad, "Start");
        assert_eq!(panel.button_bindings()[7], "PadStart");
        assert_eq!(
            Panel::for_entity("F16").unwrap().button_bindings()[7],
            "pause"
        );
        assert_eq!(
            rows.iter().find(|r| r.id == "flightMode").unwrap().buttons[0].pad,
            "D-pad ↑ / D-pad ↓"
        );
        let deck = panel.instruments();
        let mode = deck
            .adjustments
            .iter()
            .find(|a| a.id == "flightMode")
            .unwrap();
        assert_eq!(mode.options, ["Position hold", "Auto level", "Acro"]);
        panel.set_level("flightMode", 2.).unwrap();
        assert!(panel.inputs().contains(&("flightMode".into(), 2.)));
        assert_eq!(
            panel.active_transmitter().unwrap().axes,
            ["yaw", "climb", "right", "forward"]
        );
        for rows in [&panel.shortcuts(), &deck.transmitter_shortcuts] {
            let climb = rows.iter().find(|r| r.id == "climb").unwrap();
            assert!(climb.buttons.iter().any(|key| key.label == "W"));
        }
        let legacy = ["arm", "forward", "right", "climb", "yaw"].map(String::from);
        panel.connect(&legacy).unwrap();
        assert!(!panel.help().contains("Flight mode"));
        assert!(panel.transmitter().is_none());
        assert!(
            !panel
                .keys()
                .any(|key| matches!(key, "PadUp" | "PadDown" | "KeyZ" | "ArrowUp"))
        );
    }

    #[test]
    fn port_and_haul_are_the_left_endpoints() {
        let panel = Panel::for_entity("Hobie16").unwrap();
        let shortcuts = panel.shortcuts();
        let keys = |id: &str| {
            let row = shortcuts.iter().find(|r| r.id == id).unwrap();
            row.buttons
                .iter()
                .map(|b| b.label.as_str())
                .collect::<Vec<_>>()
        };
        assert_eq!(keys("helm"), ["A", "D"]);
        assert_eq!(keys("winch"), ["S", "W"]);
    }

    #[test]
    fn commands_are_checked_against_the_actual_scenario() {
        let mut panel = Panel::for_entity("F16").unwrap();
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
        let rows = panel.shortcuts();
        let alternate = |name: &str| {
            rows.iter()
                .flat_map(|row| &row.buttons)
                .find(|b| b.label == name)
                .unwrap()
                .pad
                .as_str()
        };
        assert_eq!(alternate("Shift+Up"), "D-pad ↓ + RS ↑");
        assert_eq!(alternate("Shift+Home"), "Press RS");
        assert_eq!(alternate("B"), "B");
        assert!(panel.help().contains("B   Parking brake"));
        assert!(panel.help().contains("Shift+Home   Reset trim"));
        assert_eq!(alternate("Space"), "A");
        assert!(panel.help().contains("Space   Wheel brakes + speed brakes"));
        assert_eq!(panel.help().matches("Space").count(), 1);
        assert!(panel.connect(&[]).is_err());
    }
}
