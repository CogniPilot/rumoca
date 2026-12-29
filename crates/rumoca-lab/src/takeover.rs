//! A manual axis follows its measured position until a pilot moves it or
//! engages its group. Automatic motion should not generate input events.
use crate::{Buttons, Gesture, Panel};

pub(crate) struct ManualAxis {
    pub command: &'static str,
    pub manual: &'static str,
    pub position: &'static str,
    pub maximum_key: &'static str,
}

impl Panel {
    pub(super) fn validate_manual_axes(&self) -> Result<(), String> {
        for (i, a) in self.manual_axes.iter().enumerate() {
            let command = self.controls.iter().find(|c| c.id == a.command);
            let manual = self.controls.iter().find(|c| c.id == a.manual);
            if !command.is_some_and(|c| matches!(c.gesture, Gesture::Ramp | Gesture::Lever))
                || !manual.is_some_and(|c| matches!(c.gesture, Gesture::Toggle))
                || !self.readouts.iter().any(|r| r.output_name == a.position)
                || self.manual_axes[..i]
                    .iter()
                    .any(|prev| prev.command == a.command)
            {
                return Err(format!("Invalid manual axis {}", a.command));
            }
        }
        Ok(())
    }

    pub(super) fn follows_automatic(&self, id: &str) -> bool {
        self.manual_axes
            .iter()
            .any(|a| a.command == id && !self.active(a.manual))
    }

    pub(super) fn follow_automatic(&mut self, values: &[f64]) {
        for a in self.manual_axes {
            if self.active(a.manual) {
                continue;
            }
            let position =
                self.readouts.iter().zip(values).find_map(|(r, v)| {
                    (r.output_name == a.position && v.is_finite()).then_some(*v)
                });
            if let Some(value) = position
                && let Some(c) = self.controls.iter_mut().find(|c| c.id == a.command)
            {
                let min = if matches!(c.gesture, Gesture::Lever) {
                    -c.limit
                } else {
                    0.
                };
                c.value = value.clamp(min, c.limit);
            }
        }
    }

    pub(super) fn take_over(&mut self, id: &str) -> Result<(), String> {
        if let Some(a) = self.manual_axes.iter().find(|a| a.command == id) {
            self.set_switch(a.manual, true)?;
        }
        Ok(())
    }

    pub(super) fn take_over_keys(&mut self, keys: &impl Buttons) {
        for a in self.manual_axes {
            let Some(c) = self.controls.iter_mut().find(|c| c.id == a.command) else {
                continue;
            };
            let stop = !a.maximum_key.is_empty() && keys.tapped(a.maximum_key);
            if stop {
                c.value = c.limit;
            }
            if stop
                || [&c.key, &c.negative_key, &c.alternate, &c.negative_alternate]
                    .into_iter()
                    .any(|key| key.held(keys) || keys.pressure(key.0) > 0.)
            {
                self.set_switch(a.manual, true)
                    .expect("validated manual switch");
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Press(&'static str);
    impl Buttons for Press {
        fn held(&self, key: &str) -> bool {
            key == self.0
        }
        fn tapped(&self, key: &str) -> bool {
            key == self.0
        }
    }

    fn sample(p: &mut Panel, jib: f64) {
        let mut values: Vec<_> = p
            .readouts
            .iter()
            .map(|r| match r.output_name {
                "actualMainCar" => 0.41,
                "actualJibCar" => 0.58,
                "workingJib" => jib,
                "crewX" => -0.42,
                "crewAcross" => 0.72,
                _ => 0.,
            })
            .collect();
        p.feedback(&mut values);
    }
    fn input(p: &Panel, name: &str) -> f64 {
        p.inputs().iter().find(|(key, _)| key == name).unwrap().1
    }

    #[test]
    fn mainsheet_and_crew_motion_have_independent_axes() {
        for (key, winch) in [("KeyW", 1.), ("KeyS", -1.)] {
            for boat in ["Hobie16", "PilothouseSloop"] {
                let mut panel = Panel::for_entity(boat).unwrap();
                panel.update(&Press(key), 0.2);
                assert_eq!(input(&panel, "winch"), winch, "{boat} {key}");
            }
        }
        for (key, delta) in [("ArrowUp", 0.12), ("ArrowDown", -0.12)] {
            let mut panel = Panel::for_entity("Hobie16").unwrap();
            sample(&mut panel, 0.);
            panel.update(&Press(key), 0.2);
            assert_eq!(input(&panel, "winch"), 0.);
            assert_eq!(input(&panel, "crewManual"), 1.);
            assert!((input(&panel, "foreAft") - (-0.42 + delta)).abs() < 1e-9);
            assert_eq!(input(&panel, "outboard"), 0.72);
        }
    }

    #[test]
    fn automatic_feedback_does_not_drive_the_controls_until_takeover() {
        let mut p = Panel::for_entity("Hobie16").unwrap();
        let before = p.inputs();
        sample(&mut p, -0.7);
        assert_eq!(before, p.inputs());
        p.update(&Press("KeyI"), 0.2);
        assert_eq!(input(&p, "jibManual"), 1.);
        assert_eq!(input(&p, "deckManual"), 0.);
        assert_eq!(input(&p, "crewManual"), 0.);
        assert!((input(&p, "jib") + 0.6).abs() < 1e-9);
        sample(&mut p, 0.85);
        assert!(input(&p, "jib") < 0.);
        p.set_level("jibManual", 0.).unwrap();
        sample(&mut p, 0.85);
        p.set_switch("jibManual", true).unwrap();
        assert_eq!(input(&p, "jib"), 0.85);
    }

    #[test]
    fn taking_one_axis_seeds_the_other_axis_of_the_group() {
        let mut p = Panel::for_entity("Hobie16").unwrap();
        sample(&mut p, 0.6);
        p.set_level("outboard", -0.35).unwrap();
        assert_eq!(input(&p, "crewManual"), 1.);
        assert_eq!(input(&p, "foreAft"), -0.42);
        assert_eq!(input(&p, "outboard"), -0.35);
        assert_eq!(input(&p, "deckManual"), 0.);
        p.set_level("jib", 0.).unwrap();
        assert_eq!(input(&p, "jibManual"), 1.);
        p.update(&Press("KeyC"), 0.02);
        assert_eq!(input(&p, "deckManual"), 1.);
        assert_eq!(input(&p, "traveler"), 1.);
        assert_eq!(input(&p, "lead"), 0.58);
        assert_eq!(input(&p, "jib"), 0.);
        p.reset();
        assert_eq!(input(&p, "deckManual"), 0.);
        assert_eq!(input(&p, "jibManual"), 0.);
        assert_eq!(input(&p, "crewManual"), 0.);
    }
}
