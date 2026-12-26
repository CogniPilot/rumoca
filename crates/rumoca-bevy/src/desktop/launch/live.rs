//! One Modelica session per controlled entity. Each reply is one committed ECS frame.
use super::{
    Catalog, Picker, Screen,
    binding::Binding,
    catalog::{Item, Point},
    controls::Keyboard,
    session::{Frame, Request, Session},
    ui::Status,
    view::{Look, Subject},
};
use bevy::prelude::*;
use rumoca_bevy::{EntityPose, multiplayer::Pose};
use rumoca_view::Panel;
use std::f32::consts::FRAC_PI_2;

#[derive(Default, Resource)]
pub struct Runtime {
    session: Option<Session>,
    panel: Panel,
    link_yaw: f32,
    pub time: f64,
    pub motion: rumoca_view::Tachometers,
    last_reset: u32,
    point: Option<usize>,
    message: String,
    waiting: bool,
    elapsed: f64,
    heading: Option<f32>,
    reset: bool,
    pub frame: Option<(Pose, Vec<Pose>)>,
}

impl Runtime {
    pub(super) fn controls(&self) -> Option<&Panel> {
        (self.session.is_some() && self.heading.is_some()).then_some(&self.panel)
    }

    fn start(
        &mut self,
        host: &super::options::Host,
        source: &Binding,
        point: &Point,
        item: &Item,
        world: &Item,
    ) {
        self.link_yaw = item.link_yaw();
        let preset = match source {
            Binding::Preset { .. } => {
                self.panel = item.panel.clone().unwrap_or_default();
                true
            }
            Binding::Standalone { .. } => false,
            Binding::Missing(_) => return,
        };
        self.panel.reset();
        let fields = self.panel.outputs(preset, item.links.len());
        match Session::open(host, source, point, fields, &world.tiles) {
            Ok(session) => {
                self.session = Some(session);
                self.waiting = true;
            }
            Err(e) => self.message = format!("Cannot start Rumoca | {e}"),
        }
    }

    fn present(
        &mut self,
        frame: Frame,
        pose: &mut Transform,
        links: &mut LinkPoses,
        look: &mut Look,
    ) -> Result<(), String> {
        if let Some(names) = frame.input_names {
            self.panel.connect(&names)?;
            self.panel.initialize(&frame.values)?;
        }
        let sample = self.panel.sample(&frame.values)?;
        self.time = frame.time;
        self.motion.sample(&self.panel, sample.readouts, frame.time);
        let root = *sample.pose;
        *pose = asset_pose(&root, self.link_yaw)?;
        links.0.clear();
        for row in sample.links {
            links
                .0
                .push(relative_pose(pose, asset_pose(row, self.link_yaw)?));
        }
        self.frame = Some((root, sample.links.to_vec()));
        let back = -forward(pose, self.link_yaw);
        let yaw = back.x.atan2(back.z);
        if let Some(last) = self.heading.replace(yaw) {
            let delta = yaw - last;
            look.yaw += delta.sin().atan2(delta.cos());
        } else {
            self.elapsed = 0.;
        }
        self.waiting = false;
        let (status, respawn) = self.panel.message(sample.readouts, frame.time);
        self.message = status;
        if respawn {
            self.reset = true;
            self.panel.reset();
        }
        Ok(())
    }

    fn update(
        &mut self,
        pose: &mut Transform,
        links: &mut LinkPoses,
        look: &mut Look,
        keys: &impl rumoca_view::Buttons,
        dt: f64,
    ) -> Result<(), String> {
        self.elapsed += dt;
        if let Some(frame) = self.session.as_ref().and_then(Session::poll) {
            self.present(frame?, pose, links, look)?;
        }
        if self.session.is_none() {
            return Ok(());
        }
        if self.heading.is_none() {
            self.message = format!("Starting Modelica  |  {:.0} s", self.elapsed);
            return Ok(());
        }
        if dt > 0. {
            self.reset |= self.panel.update(keys, dt);
        }
        if self.waiting || (!self.reset && (dt == 0. || self.elapsed <= 0.)) {
            return Ok(());
        }
        if let Some(port) = &self.session
            && port.step(Request {
                inputs: self.panel.inputs(),
                dt: self.elapsed,
                reset: self.reset,
            })
        {
            self.waiting = true;
            self.elapsed = 0.;
            self.reset = false;
        }
        Ok(())
    }
}

pub fn drive(
    s: Res<Picker>,
    c: Res<Catalog>,
    mut state: ResMut<Runtime>,
    mut look: ResMut<Look>,
    time: Res<Time>,
    keys: Res<ButtonInput<KeyCode>>,
    pad: Res<super::pad::Pad>,
    mut subjects: Query<(&mut Transform, &mut LinkPoses), With<Subject>>,
    mut text: Query<&mut Text, With<Status>>,
) {
    if s.screen != Screen::Running {
        if state.session.is_some() || !state.message.is_empty() {
            *state = Runtime::default();
        }
        return;
    }
    let world = &c.worlds[s.world];
    let entity = &c.entities[s.entity];
    if entity.rig.is_some() || entity.files.is_empty() {
        return;
    }
    let Some(source) = world.bindings.get(&entity.id) else {
        return;
    };
    if matches!(source, Binding::Missing(_)) {
        return;
    };
    let Ok((mut pose, mut links)) = subjects.single_mut() else {
        return;
    };
    if state.point != Some(s.point) {
        *state = Runtime {
            point: Some(s.point),
            last_reset: s.overlay.reset,
            ..default()
        };
    }
    if state.session.is_none() && state.message.is_empty() {
        state.start(&c.host, source, &world.spawn_points[s.point], entity, world);
    }
    if s.overlay.reset != state.last_reset {
        state.last_reset = s.overlay.reset;
        state.panel.reset();
        state.reset = true;
    }
    if let Err(e) = state.update(
        &mut pose,
        &mut links,
        &mut look,
        &super::pad::Inputs(Keyboard(&keys), &pad),
        if s.paused {
            0.
        } else {
            time.delta_secs_f64() * s.overlay.speed()
        },
    ) {
        error!("{e}");
        state.session = None;
        state.message = e;
    }
    if let Ok(mut label) = text.single_mut() {
        let mut message = state.message.clone();
        if s.paused {
            message.push_str("\nPaused   |   P to resume");
        }
        if label.0 != message {
            label.0 = message;
        }
    }
}

// Standard glTF forward is -Z. A model exported with FLU axes can override the yaw.
pub const GLB_FORWARD: f32 = -FRAC_PI_2;

pub fn forward(pose: &Transform, yaw: f32) -> Vec3 {
    pose.rotation * Quat::from_rotation_y(-yaw) * Vec3::X
}

fn body_pose(row: &[f64]) -> Result<Transform, String> {
    EntityPose::from_enu_row(1., 1., row)
        .and_then(|p| p.transform())
        .map_err(|e| e.to_string())
}

pub fn glb_pose(row: &[f64]) -> Result<Transform, String> {
    asset_pose(row, GLB_FORWARD)
}

fn asset_pose(row: &[f64], yaw: f32) -> Result<Transform, String> {
    let mut p = body_pose(row)?;
    p.rotation *= Quat::from_rotation_y(yaw);
    Ok(p)
}

pub fn relative_pose(parent: &Transform, child: Transform) -> Transform {
    let inv = parent.rotation.inverse();
    Transform::from_translation(inv * (child.translation - parent.translation))
        .with_rotation(inv * child.rotation)
}

#[derive(Component, Default)]
pub struct LinkPoses(pub Vec<Transform>);
#[derive(Component)]
pub struct ArticulatedLink {
    owner: Entity,
    slot: usize,
    part: Part,
}

enum Part {
    Link,
    Sharp,
    Swept,
}

fn link_part(name: &str) -> (&str, Part) {
    if let Some(root) = name.strip_suffix("_Sharp") {
        (root, Part::Sharp)
    } else if let Some(root) = name.strip_suffix("_Swept") {
        (root, Part::Swept)
    } else {
        (name, Part::Link)
    }
}

pub fn bind_links(
    mut commands: Commands,
    s: Res<Picker>,
    c: Res<Catalog>,
    nodes: Query<(Entity, &Name), Added<Name>>,
    parents: Query<&ChildOf>,
    owners: Query<(), With<LinkPoses>>,
) {
    if s.screen != Screen::Running {
        return;
    }
    let links = &c.entities[s.entity].links;
    if links.is_empty() {
        return;
    }
    for (entity, name) in &nodes {
        let (root, part) = link_part(name.as_str());
        if let Some(slot) = links.iter().position(|link| link == root)
            && let Some(owner) = parents.iter_ancestors(entity).find(|e| owners.contains(*e))
        {
            commands
                .entity(entity)
                .insert(ArticulatedLink { owner, slot, part });
        }
    }
}
pub fn move_links(
    s: Res<Picker>,
    runtime: Res<Runtime>,
    owners: Query<(&LinkPoses, Has<Subject>)>,
    mut nodes: Query<(&ArticulatedLink, &mut Transform, &mut Visibility)>,
) {
    for (link, mut t, mut visibility) in &mut nodes {
        let Ok((poses, local)) = owners.get(link.owner) else {
            continue;
        };
        if matches!(link.part, Part::Link) {
            if let Some(pose) = poses.0.get(link.slot) {
                *t = *pose;
            }
            continue;
        }
        let swept = local && !s.paused && runtime.motion.swept(link.slot);
        let visible = matches!(link.part, Part::Swept) == swept;
        if visible {
            t.scale = Vec3::ONE;
        }
        visibility.set_if_neq(if visible {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn wheel_follows_live_hub_and_axle_in_chassis_space() {
        let body = glb_pose(&[-60., 0., 2., 1., 0., 0., 0.]).unwrap();
        let wheel = glb_pose(&[-58.49, 0.853, 2.407, 0.70710678, 0., 0.70710678, 0.]).unwrap();
        let local = relative_pose(&body, wheel);
        assert!(
            local
                .translation
                .abs_diff_eq(Vec3::new(-0.853, 0.407, -1.51), 1e-5)
        );
        assert!((local.rotation * Vec3::Y).abs_diff_eq(Vec3::NEG_Z, 1e-5));
    }
}
