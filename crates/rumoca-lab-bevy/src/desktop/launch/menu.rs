use super::{Action, Catalog, Picker, Screen, ui::*};
use bevy::prelude::*;

mod generated {
    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab-bevy/src/desktop/launch/menu/generated.rs"
    ));
}
use super::RenderMode;
pub(super) use generated::{HARDWARE, discoverable, placement, wardrobe};
use generated::{LAUNCHER, RENDERERS};

pub fn renderer_label(mode: RenderMode) -> &'static str {
    RENDERERS.iter().find(|(m, _)| *m == mode).unwrap().1
}
pub fn next_renderer(mode: RenderMode) -> RenderMode {
    let i = RENDERERS.iter().position(|(m, _)| *m == mode).unwrap();
    let next = rumoca_lab::actions::next_choice(i, RENDERERS.len(), 0).unwrap();
    RENDERERS[next].0
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Binding {
    Title,
    Mode,
    Solo,
    Multiplayer,
    Rooms,
    World,
    Entity,
    Spawn,
    Renderer,
    Options,
    Start,
    Training,
    Hardware,
}
#[derive(Clone, Copy, Debug)]
enum Role {
    Directory,
    Action,
    Title,
    Label,
    Choice,
    Selector,
    Disclosure,
    Primary,
    Link,
}

struct Widget {
    row: u8,
    role: Role,
    binding: Binding,
    label: &'static str,
    active: &'static str,
    key: &'static str,
    href: &'static str,
}

pub fn start_pressed(keys: &ButtonInput<KeyCode>) -> bool {
    LAUNCHER.iter().any(|w| {
        w.binding == Binding::Start
            && match w.key {
                "Enter" => {
                    keys.just_pressed(KeyCode::Enter) || keys.just_pressed(KeyCode::NumpadEnter)
                }
                "Space" => keys.just_pressed(KeyCode::Space),
                _ => false,
            }
    })
}

pub(super) fn selectors(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
    for group in LAUNCHER.chunk_by(|l, r| l.row == r.row) {
        if group.iter().all(|w| matches!(w.role, Role::Selector)) {
            p.spawn(row()).with_children(|r| {
                for w in group {
                    w.draw(r, s, c);
                }
            });
        }
    }
}

pub fn render(p: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog, mark: ImageNode) {
    for group in LAUNCHER.chunk_by(|l, r| l.row == r.row) {
        if group[0].binding == Binding::Options && s.can_measure(c) {
            s.execution_choices(p);
        }
        if group[0].binding == Binding::Rooms && s.fleet.is_none() {
            continue;
        }
        if group.iter().any(|w| w.binding == Binding::Start) && s.contest(c).is_some() {
            use super::teams::Mode;
            use rumoca_lab::deck::{FLY_MATCH, WATCH_MATCH};
            p.spawn(row()).with_children(|r| {
                button(r, FLY_MATCH, Action::Contest(Mode::Fly), BASE, MINT, 44.);
                button(
                    r,
                    WATCH_MATCH,
                    Action::Contest(Mode::Watch),
                    BASE,
                    MINT,
                    44.,
                );
            });
        }
        p.spawn(row()).with_children(|r| {
            for w in group {
                if w.binding == Binding::Title {
                    r.spawn((
                        mark.clone(),
                        Pickable::IGNORE,
                        Node {
                            width: px(40),
                            height: px(40),
                            flex_shrink: 0.,
                            ..default()
                        },
                    ));
                }
                w.draw(r, s, c);
            }
        });
        if s.advanced && group.iter().any(|w| w.binding == Binding::Options) {
            p.spawn(label(
                "Drag to orbit   |   Scroll to zoom   |   Esc to return",
                15.,
                MUTED,
            ));
        }
    }
}

impl Widget {
    fn draw(&self, r: &mut ChildSpawnerCommands, s: &Picker, c: &Catalog) {
        let world = &c.worlds[s.world];
        let entity = &c.entities[s.entity];
        let point = &world.spawn_points[s.point];
        let name = self.label;
        match (self.role, self.binding) {
            (Role::Title, _) => {
                r.spawn(label(name, 38., TEXT));
            }
            (Role::Label, _) => {
                r.spawn(label(name, 15., MUTED));
            }
            (Role::Choice, Binding::Solo) => button(
                r,
                name,
                Action::Solo,
                if s.fleet.is_none() { SELECT } else { FIELD },
                TEXT,
                44.,
            ),
            (Role::Choice, Binding::Multiplayer) => button(
                r,
                name,
                Action::Multiplayer,
                if s.fleet.is_some() { SELECT } else { FIELD },
                TEXT,
                44.,
            ),
            (Role::Directory, Binding::Rooms) => button(
                r,
                &format!("{name}    |    Public room {}    >", s.fleet.unwrap_or(1)),
                Action::Multiplayer,
                FIELD,
                TEXT,
                40.,
            ),
            (Role::Selector, Binding::World) => selector(r, name, &world.name, Screen::Worlds),
            (Role::Selector, Binding::Entity) => selector(r, name, &entity.name, Screen::Entities),
            (Role::Selector, Binding::Spawn) => selector(r, name, &point.label, Screen::Spawns),
            (Role::Selector, Binding::Renderer) => {
                r.spawn(Node {
                    flex_direction: FlexDirection::Column,
                    flex_grow: 1.,
                    flex_basis: px(0),
                    row_gap: px(6),
                    ..default()
                })
                .with_children(|column| {
                    column.spawn(label(name, 15., TEXT));
                    full(
                        column,
                        renderer_label(s.renderer),
                        Action::Renderer,
                        FIELD,
                        TEXT,
                        44.,
                    );
                });
            }
            (Role::Disclosure, Binding::Options) => button(
                r,
                if s.advanced { self.active } else { name },
                Action::Advanced,
                FIELD,
                TEXT,
                44.,
            ),
            (Role::Primary, Binding::Start) => button(
                r,
                if entity.opens_editor() {
                    self.active
                } else {
                    name
                },
                Action::Start,
                MINT,
                BASE,
                48.,
            ),
            (Role::Action, Binding::Hardware) => {
                button(r, name, Action::Open(Screen::Hardware), FIELD, TEXT, 40.)
            }
            (Role::Link, _) => button(r, name, Action::Browse(self.href), BASE, MINT, 40.),
            _ => warn!(
                "Unsupported launcher widget {:?} {:?}",
                self.binding, self.role
            ),
        }
    }
}

pub fn browse(root: &str, href: &str) {
    let url = format!("{}/{}", root.trim_end_matches('/'), href);
    if !(url.starts_with("https://") || url.starts_with("http://")) {
        error!("--web-url must be an HTTP or HTTPS URL");
        return;
    }
    std::thread::spawn(move || {
        #[cfg(target_os = "macos")]
        let mut opener = std::process::Command::new("open");
        #[cfg(target_os = "windows")]
        let mut opener = {
            let mut cmd = std::process::Command::new("rundll32.exe");
            cmd.arg("url.dll,FileProtocolHandler");
            cmd
        };
        #[cfg(not(any(target_os = "macos", target_os = "windows")))]
        let mut opener = std::process::Command::new("xdg-open");
        if !opener
            .arg(&url)
            .status()
            .is_ok_and(|status| status.success())
        {
            error!("Cannot open {url}");
        }
    });
}
