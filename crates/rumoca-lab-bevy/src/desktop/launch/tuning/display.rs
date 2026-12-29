use super::{Command, H, Phase, Picker, Report, Trial};
use crate::launch::{Action, Catalog, hardware, menu, teams::Mode, ui::*};
use bevy::prelude::*;
use rumoca_lab::deck::{FLY_MATCH, WATCH_MATCH};

impl Picker {
    pub(in crate::launch) fn execution_choices(&self, p: &mut ChildSpawnerCommands) {
        let enabled = self.hardware.optimized;
        p.spawn(row()).with_children(|r| {
            r.spawn(label(H.build, 15., TEXT));
            for (name, choice) in [(H.precompiled, false), (H.optimized, true)] {
                let bg = if choice == enabled { SELECT } else { FIELD };
                button(
                    r,
                    name,
                    Action::Hardware(hardware::Command::Mode(choice)),
                    bg,
                    TEXT,
                    38.,
                );
            }
        });
        p.spawn(label(
            if enabled { H.native_explain } else { H.quick },
            14.,
            MUTED,
        ));
    }

    fn targets(&self, p: &mut ChildSpawnerCommands) {
        p.spawn(row()).with_children(|r| {
            r.spawn(label(H.target, 15., TEXT));
            for hz in H.targets {
                let bg = if self.tuning.target() == hz {
                    SELECT
                } else {
                    FIELD
                };
                button(
                    r,
                    &format!("{hz} {}", H.fps),
                    Action::Tune(Command::Target(hz)),
                    bg,
                    TEXT,
                    36.,
                );
            }
        });
    }

    pub(in crate::launch) fn optimized_summary(&self) -> Option<String> {
        if self.tuning.active() || !self.hardware.optimized {
            return None;
        }
        self.hardware.plan()
    }

    pub(in crate::launch) fn scene_settings(&self, p: &mut ChildSpawnerCommands, c: &Catalog) {
        p.spawn(label(H.test_scene, 28., TEXT));
        menu::selectors(p, self, c);
        self.targets(p);
        if !self.can_measure(c) {
            p.spawn(label(H.unavailable, 15., MUTED));
        } else {
            p.spawn(row()).with_children(|r| {
                button(r, H.run, Action::Tune(Command::Run(None)), MINT, BASE, 40.);
                if self.contest(c).is_some() {
                    for (name, mode) in [(FLY_MATCH, Mode::Fly), (WATCH_MATCH, Mode::Watch)] {
                        button(
                            r,
                            name,
                            Action::Tune(Command::Run(Some(mode))),
                            FIELD,
                            TEXT,
                            40.,
                        );
                    }
                }
            });
        }
        if self.tuning.failed {
            p.spawn(label(H.failed, 15., HIGHLIGHT));
        } else if let Some(report) = &self.tuning.report {
            report.render(p, c, self.tuning.target());
        } else {
            p.spawn(label(H.first_run, 15., MUTED));
        }
        p.spawn(row()).with_children(|r| {
            if !self.tuning.failed
                && let Some(choice) = self.recommendation()
            {
                button(
                    r,
                    &format!("{} · {}", H.apply, choice.label),
                    Action::Tune(Command::Apply),
                    MINT,
                    BASE,
                    40.,
                );
            }
            button(r, H.close, Action::Back, FIELD, TEXT, 40.);
        });
    }

    pub(in crate::launch) fn testing(&self, p: &mut ChildSpawnerCommands, c: &Catalog) {
        if let Some(trial) = &self.tuning.trial {
            trial.loading(p, c, self.hardware.plan());
            if !self.hardware.busy()
                && let Some(plan) = self.hardware.plan()
            {
                p.spawn(label(plan, 14., MUTED));
            }
        }
    }

    pub(in crate::launch) fn trial_overlay(&self, p: &mut ChildSpawnerCommands, c: &Catalog) {
        if !self.tuning.active() {
            return;
        }
        p.spawn((
            Node {
                position_type: PositionType::Absolute,
                bottom: px(18),
                right: px(18),
                width: px(330),
                max_width: percent(95),
                row_gap: px(7),
                flex_direction: FlexDirection::Column,
                padding: UiRect::all(px(16)),
                border_radius: BorderRadius::all(px(14)),
                ..default()
            },
            BackgroundColor(CARD),
            ZIndex(100),
        ))
        .with_children(|panel| self.testing(panel, c));
    }
}

impl Report {
    fn scene_label(&self, c: &Catalog) -> String {
        let w = &c.worlds[self.scene.world];
        format!(
            "{} · {} · {} · {}",
            w.name,
            c.entities[self.scene.entity].name,
            w.spawn_points[self.scene.point].label,
            menu::renderer_label(self.scene.renderer)
        )
    }

    fn render(&self, p: &mut ChildSpawnerCommands, c: &Catalog, target: u32) {
        let label_text = format!(
            "{} · {} × {} · {} {}\n{}",
            H.reference,
            self.size.x,
            self.size.y,
            H.local_count,
            self.scene.count(c),
            self.scene_label(c)
        );
        p.spawn(label(label_text, 15., TEXT));
        p.spawn((
            Node {
                row_gap: px(5),
                flex_direction: FlexDirection::Column,
                padding: UiRect::all(px(11)),
                ..default()
            },
            BackgroundColor(BASE),
        ))
        .with_children(|r| {
            hardware::cells(r, [H.quality, H.fps, H.p95, H.pace, H.frames], MUTED);
            for result in &self.rows {
                let stats = result.stats;
                hardware::cells(
                    r,
                    [
                        result.choice.label,
                        &format!("{:.1}", stats.fps),
                        &format!("{:.2} {}", stats.p95_ms, H.units),
                        &format!("{:.2}×", stats.realtime),
                        &stats.frames.to_string(),
                    ],
                    TEXT,
                );
            }
        });
        let name = self.best(target).map_or(H.no_target.to_owned(), |q| {
            format!("{} · {}", H.recommended, q.label)
        });
        p.spawn(label(
            format!(
                "{name} · {} {:.2} {}",
                H.budget,
                1000. / f64::from(target),
                H.units
            ),
            14.,
            MINT,
        ));
    }
}

impl Trial {
    fn loading(&self, p: &mut ChildSpawnerCommands, c: &Catalog, plan: Option<String>) {
        let phase = match &self.phase {
            Phase::Loading(_) if self.launch => plan.as_deref().unwrap_or(H.planning),
            Phase::Loading(_) => H.compile,
            Phase::Warming(_) => H.warming,
            Phase::Sampling(_, _) => H.testing,
        };
        p.spawn(label(
            if self.launch {
                H.optimize
            } else {
                H.test_scene
            },
            20.,
            TEXT,
        ));
        p.spawn(label(self.report.scene_label(c), 14., MUTED));
        let status = if self.launch {
            format!(
                "{} {} · {}",
                H.local_count,
                self.report.scene.count(c),
                phase
            )
        } else if self.report.rows.len() < super::Id::Quality.widget().choices.len() {
            format!(
                "{} {} · {} · {}",
                H.local_count,
                self.report.scene.count(c),
                self.choice().label,
                phase
            )
        } else {
            format!("{} {}", H.local_count, self.report.scene.count(c))
        };
        p.spawn(label(status, 14., MINT));
        full(p, H.cancel, Action::Tune(Command::Cancel), FIELD, TEXT, 38.);
    }
}
