// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Checked launch dimensions for a floating robot with optional free payload.
use super::NU;

#[derive(Clone, Copy)]
pub(crate) struct Scene {
    payload: bool,
}

impl Scene {
    pub(crate) const ROBOT: Self = Self::new(false);

    pub(crate) const fn new(payload: bool) -> Self {
        Self { payload }
    }

    pub(super) fn symbol(self, op: &str) -> String {
        let prefix = if self.payload { "G1Carry" } else { "G1Split" };
        format!("{prefix}_{op}")
    }

    pub(super) const fn roots(self) -> usize {
        1 + self.payload as usize
    }

    pub(crate) const fn velocity(self) -> usize {
        NU + 6 * self.roots()
    }

    pub(crate) const fn position(self) -> usize {
        self.velocity() + self.roots()
    }

    pub(crate) const fn state(self) -> usize {
        self.position() + self.velocity()
    }

    pub(crate) const fn gradient(self) -> usize {
        self.state() + NU
    }

    pub(crate) const fn input(self) -> usize {
        self.gradient() + self.velocity() + 4
    }

    pub(crate) const fn output(self) -> usize {
        self.state() + 2 * self.velocity() + 2 + self.roots()
    }

    pub(super) const fn observation(self) -> usize {
        // The motion channels refer to the robot links and the world.
        self.position() + 16 * super::BODY_ROWS
    }
}

#[cfg(test)]
mod tests {
    use super::Scene;

    #[test]
    fn a_free_payload_adds_no_motor_commands() {
        for (scene, widths) in [
            (Scene::ROBOT, [139, 144, 71, 100, 532]),
            (Scene::new(true), [158, 170, 84, 113, 539]),
        ] {
            assert_eq!(
                [
                    scene.input(),
                    scene.output(),
                    scene.state(),
                    scene.gradient(),
                    scene.observation()
                ],
                widths
            );
        }
    }
}
