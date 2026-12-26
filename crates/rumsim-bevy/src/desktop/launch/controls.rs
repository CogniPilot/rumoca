//! Convert host input to the keys declared by Rumoca.GUI.
use bevy::{
    prelude::*,
    reflect::enums::{DynamicEnum, Enum},
};
use rumsim_session::{Buttons, Panel};

pub struct Keyboard<'a>(pub &'a ButtonInput<KeyCode>);
impl Buttons for Keyboard<'_> {
    fn held(&self, code: &str) -> bool {
        self.0.get_pressed().any(|key| key.variant_name() == code)
    }
    fn tapped(&self, code: &str) -> bool {
        self.0
            .get_just_pressed()
            .any(|key| key.variant_name() == code)
    }
}
pub fn read(bytes: &[u8]) -> Result<Panel, String> {
    let panel = Panel::from_json(bytes)?;
    for code in panel.keys() {
        if KeyCode::from_reflect(&DynamicEnum::new(code, ())).is_none() {
            return Err(format!("Unknown control key {code}"));
        }
    }
    Ok(panel)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn profile(id: &str) -> Panel {
        let path = std::path::Path::new(super::super::options::WORKSPACE)
            .join(format!("packages/sim/viewer/gui-{id}.json"));
        let mut p = read(&std::fs::read(path).unwrap()).unwrap();
        p.reset();
        p
    }
    fn value(panel: &Panel, id: &str) -> f64 {
        panel
            .inputs()
            .iter()
            .find(|(name, _)| name == id)
            .unwrap()
            .1
    }
    #[test]
    fn cold_start_trim_and_interlock() {
        use KeyCode::*;
        let mut p = profile("f16");
        let mut keys = ButtonInput::default();
        keys.press(KeyW);
        p.update(&Keyboard(&keys), 1.);
        assert_eq!(value(&p, "throttle"), 0.);
        assert_eq!(value(&p, "brakeCommand"), 1.);
        keys.press(KeyE);
        keys.press(KeyB);
        p.update(&Keyboard(&keys), 1.);
        assert_eq!(value(&p, "throttle"), 0.25);
        assert_eq!(value(&p, "brakeCommand"), 0.);
        keys.clear();
        keys.press(ArrowLeft);
        keys.press(ShiftLeft);
        keys.press(Space);
        p.update(&Keyboard(&keys), 0.01);
        assert_eq!(value(&p, "aileronCommand"), 0.);
        assert_eq!(value(&p, "aileronTrim"), 0.1f64.to_radians());
        assert_eq!(value(&p, "brakeCommand"), 1.);
        assert_eq!(value(&p, "speedBrakeCommand"), 1.);
        keys.clear();
        keys.press(Home);
        assert!(!p.update(&Keyboard(&keys), 0.01));
        assert_eq!(value(&p, "aileronTrim"), 0.);
    }
    #[test]
    fn driving_accepts_arrow_keys_and_shift_boost() {
        use KeyCode::*;
        let mut p = profile("defender110");
        let mut keys = ButtonInput::default();
        for key in [ArrowUp, ArrowLeft, ShiftLeft, KeyR] {
            keys.press(key);
        }
        p.update(&Keyboard(&keys), 0.01);
        for (id, n) in [
            ("drive", 1.),
            ("steering", -1.),
            ("boost", 1.),
            ("reverseRequest", 1.),
        ] {
            assert_eq!(value(&p, id), n);
        }
    }
}
