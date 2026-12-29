use rumoca_lab::{Buttons, deck::STORE_BINDINGS, traffic::arena::Aircraft};

#[derive(Clone, Copy, Default)]
pub struct Triggers {
    taps: u32,
    down: u32,
}

fn reserved(key: &str) -> bool {
    STORE_BINDINGS.iter().any(|b| key == b.1 || key == b.2)
}

/// A match consumes each key exactly once, including when its alternate
/// binding is normally used by an airframe control.
pub struct AirframeKeys<'a, B>(pub &'a B);
impl<B: Buttons> Buttons for AirframeKeys<'_, B> {
    fn held(&self, key: &str) -> bool {
        !reserved(key) && self.0.held(key)
    }
    fn tapped(&self, key: &str) -> bool {
        !reserved(key) && self.0.tapped(key)
    }
    fn pressure(&self, key: &str) -> f64 {
        if reserved(key) {
            0.
        } else {
            self.0.pressure(key)
        }
    }
}

impl Triggers {
    pub fn sample(&mut self, buttons: &impl Buttons) {
        self.down = 0;
        for (k, &(_, key, alternate, _, _)) in STORE_BINDINGS.iter().enumerate() {
            if buttons.tapped(key) || buttons.tapped(alternate) {
                self.taps |= 1 << k;
            }
            if buttons.held(key) || buttons.held(alternate) {
                self.down |= 1 << k;
            }
        }
    }
    pub(super) fn merge(&mut self, incoming: Self) {
        self.down = incoming.down;
        self.taps |= incoming.taps;
    }
    pub(super) fn tapped(self, action: &str) -> bool {
        STORE_BINDINGS
            .iter()
            .enumerate()
            .any(|(k, binding)| binding.0 == action && self.taps & (1 << k) != 0)
    }

    pub(super) fn apply(self, a: &mut Aircraft) {
        for (k, binding) in STORE_BINDINGS.iter().enumerate() {
            let on = a.manual && ((self.taps | self.down) & (1 << k)) != 0;
            match binding.0 {
                "missile" => a.missile = on,
                "cannon" => a.cannon = on,
                "chaff" => a.chaff = on,
                "flare" => a.flare = on,
                _ => {}
            }
        }
    }
    pub fn consumed(&mut self) {
        self.taps = 0;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    struct Key(&'static str);
    impl Buttons for Key {
        fn tapped(&self, k: &str) -> bool {
            k == self.0
        }
        fn held(&self, k: &str) -> bool {
            k == self.0
        }
    }
    #[test]
    fn quick_taps_survive_command_coalescing_once() {
        let mut input = Triggers::default();
        input.sample(&Key("PadLB"));
        input.merge(Triggers::default());
        let mut aircraft = Aircraft {
            manual: true,
            ..Default::default()
        };
        input.apply(&mut aircraft);
        assert!(aircraft.missile);
        assert!(input.tapped("missile"));
        input.consumed();
        assert!(!input.tapped("missile"));
        input.apply(&mut aircraft);
        assert!(!aircraft.missile);
    }
    #[test]
    fn keyboard_and_pad_match_the_authored_controls() {
        for key in ["PadRB", "KeyR", "PadX", "Comma", "PadB", "Period"] {
            let mut input = Triggers::default();
            input.sample(&Key(key));
            assert!(!AirframeKeys(&Key(key)).held(key));
            let mut plane = Aircraft {
                manual: true,
                ..Default::default()
            };
            input.apply(&mut plane);
            assert_eq!(plane.cannon, matches!(key, "PadRB" | "KeyR"));
            assert_eq!(plane.chaff, matches!(key, "PadX" | "Comma"));
            assert_eq!(plane.flare, matches!(key, "PadB" | "Period"));
        }
    }
}
