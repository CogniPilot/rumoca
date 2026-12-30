//! One Modelica session per controlled entity. Each reply is one committed ECS frame.
use super::{
    Catalog, Picker, Screen,
    binding::Binding,
    catalog::{Item, Point},
    controls::Keyboard,
    session::{
        Frame, Request, Session,
        formation::{AirframeKeys, Snapshot, Triggers},
    },
    ui::Status,
    view::{Look, Subject},
};
use bevy::prelude::*;
use rumoca_adapter_bevy::EntityPose;
use rumoca_lab::Panel;
use rumoca_lab_bevy::multiplayer::Pose;
use std::f32::consts::FRAC_PI_2;

#[derive(Default, Resource)]
pub struct Runtime {
    pub(super) team: Option<Snapshot>,
    pub(super) team_changed: bool,
    next_links: LinkPoses,
    stores: Triggers,
    pub(super) session: Option<Session>,
    launch: super::ready::Launch,
    profile: bool,
    panel: Panel,
    link_yaw: f32,
    link_rotation: Quat,
    pub(super) groups: Vec<rumoca_lab::instances::Set>,
    pub(super) instances: Vec<f64>,
    pub(super) points: Vec<f32>,
    pub(super) boxes: Vec<[f64; 7]>,
    pub time: f64,
    pub(super) instruments: Vec<f64>,
    pub(super) audio: Option<rumoca_lab::audio::Output>,
    aftermath: f64,
    previous_view: Option<usize>,
    awaiting_reset: bool,
    committed_epoch: Option<std::time::Instant>,
    pub motion: rumoca_lab::Tachometers,
    pub(super) environment: rumoca_lab::environment::Environment,
    pub(super) surface: Option<rumoca_lab::water::Surface>,
    last_reset: u32,
    point: Option<(usize, usize)>,
    message: String,
    startup: Option<std::time::Instant>,
    heading: Option<f32>,
    reset: bool,
    pub frame: Option<(Pose, Vec<Pose>)>,
}

impl Runtime {
    pub(super) fn street_commit(&self) -> Option<(std::time::Instant, f64)> {
        self.session.as_ref()?;
        Some((self.committed_epoch?, self.time))
    }

    pub(super) fn loading(&self) -> bool {
        self.startup.is_some()
    }

    fn status(&self) -> String {
        use rumoca_lab::actions::{LOADING, PREPARING_FRAME, STARTUP_SECONDS};
        let Some(start) = self.startup else {
            return self.message.clone();
        };
        let phase = if self.heading.is_some() {
            PREPARING_FRAME
        } else {
            LOADING
        };
        format!(
            "{phase}   ·   {} {STARTUP_SECONDS}",
            start.elapsed().as_secs()
        )
    }

    pub(super) fn failed(&self) -> bool {
        self.session.is_none() && !self.message.is_empty()
    }

    pub fn place_point(&mut self, tool: usize, east: f64, north: f64) -> Result<(), String> {
        self.panel.place_point(tool, east, north)
    }

    pub(super) fn read(&self, name: &str) -> Option<f32> {
        if let Some(x) = self.team.as_ref().and_then(|t| t.read(name)) {
            return Some(x);
        }
        let index = self
            .panel
            .readouts
            .iter()
            .position(|r| r.output_name == name)?;
        self.instruments
            .get(index)
            .map(|&x| x as f32)
            .filter(|x| x.is_finite())
    }

    pub(super) fn body(&self) -> Option<Transform> {
        body_pose(&self.frame.as_ref()?.0).ok()
    }

    pub(super) fn presentation_time(&self) -> f64 {
        self.time + self.aftermath
    }

    pub(super) fn terrain_clearance(&self) -> Option<f32> {
        self.read("heightAboveTerrain")
            .or_else(|| self.read("heightAboveAirport"))
            .filter(|height| height.is_finite())
    }

    pub(super) fn controls(&self) -> Option<&Panel> {
        (self.session.is_some() && self.heading.is_some()).then_some(&self.panel)
    }

    pub(super) fn controls_mut(&mut self) -> Option<&mut Panel> {
        (self.session.is_some() && self.heading.is_some()).then_some(&mut self.panel)
    }

    fn start(&mut self, c: &Catalog, s: &Picker, source: &Binding, point: &Point, item: &Item) {
        self.link_yaw = item.link_yaw();
        self.link_rotation = item.link_rotation();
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
        let session = if s.formation.is_some() {
            Session::formation(c, s)
        } else {
            Session::open(c, s, source, point, fields)
        };
        match session {
            Ok(session) => {
                self.session = Some(session);
                self.startup = Some(std::time::Instant::now());
            }
            Err(e) => self.message = format!("Cannot start Rumoca | {e}"),
        }
    }

    fn present(
        &mut self,
        frame: Frame,
        mut pose: Mut<'_, Transform>,
        links: Mut<'_, LinkPoses>,
        look: &mut Look,
    ) -> Result<(), String> {
        if let Some(names) = frame.input_names {
            self.panel.connect(&names)?;
            self.environment.connect(&names);
            self.panel.initialize(&frame.values)?;
        }
        let sample = self.panel.sample(&frame.values)?;
        if let Some(groups) = frame.groups {
            self.groups = groups;
        }
        self.instances = frame.instances;
        self.points = frame.points;
        self.boxes = frame.boxes;
        self.time = frame.time;
        self.surface = frame.surface;
        if self.awaiting_reset || self.committed_epoch.is_none() {
            self.committed_epoch = Some(std::time::Instant::now());
        }
        self.awaiting_reset = false;
        self.aftermath = 0.;
        self.instruments.clear();
        self.instruments.extend_from_slice(sample.readouts);
        self.panel.feedback(&mut self.instruments);
        self.motion.sample(&self.panel, sample.readouts, frame.time);
        let root = *sample.pose;
        pose.set_if_neq(asset_pose(&root, self.link_yaw)?);
        self.next_links.0.clear();
        for row in sample.links {
            let mut part = body_pose(row)?;
            part.rotation *= self.link_rotation;
            self.next_links.0.push(relative_pose(&pose, part));
        }
        self.next_links.commit(links);
        let (recorded, rows) = self.frame.get_or_insert_with(|| (root, Vec::new()));
        *recorded = root;
        rows.clear();
        rows.extend_from_slice(sample.links);
        let back = -forward(&pose, self.link_yaw);
        let yaw = back.x.atan2(back.z);
        if let Some(last) = self.heading.replace(yaw) {
            let delta = yaw - last;
            if !look.fixed() {
                look.yaw += delta.sin().atan2(delta.cos());
            }
        }
        self.team = frame.team;
        self.team_changed = true;
        self.message = self.team.as_ref().map_or_else(
            || self.panel.message(sample.readouts, frame.time).0,
            Snapshot::status,
        );
        Ok(())
    }

    fn impact_view(&mut self, view: usize, count: impl FnOnce() -> usize) -> Option<usize> {
        let terminal = self.team.as_ref().map_or_else(
            || self.panel.respawn_at(&self.instruments).is_some(),
            |team| team.watching,
        );
        if !terminal && self.previous_view.is_none() {
            return None;
        }
        super::view::impact_camera(view, &mut self.previous_view, terminal, count())
    }

    fn playback_speed(&mut self, elapsed: f64, speed: f64) -> f64 {
        if self.team.is_some() || self.panel.respawn_at(&self.instruments).is_none() {
            return speed;
        }
        self.aftermath += elapsed * speed;
        let (message, expired) = self
            .panel
            .message(&self.instruments, self.presentation_time());
        self.message = message;
        if expired {
            self.reset = true;
            self.panel.reset();
        }
        0.
    }

    fn update(
        &mut self,
        pose: Mut<'_, Transform>,
        links: Mut<'_, LinkPoses>,
        look: &mut Look,
        keys: &mut super::pad::Inputs<'_>,
        elapsed: f64,
        speed: f64,
    ) -> Result<(), String> {
        self.team_changed = false;
        if let Some(frame) = self.session.as_ref().and_then(Session::poll) {
            self.present(frame?, pose, links, look)?;
        }
        if self.session.is_none() || self.awaiting_reset || self.heading.is_none() {
            return Ok(());
        }
        let dt = keys.advance(&self.panel, elapsed, speed);
        if speed > 0. {
            if let Some(team) = &self.team
                && team.arena.armed()
                && team.planes[0].body.manual
            {
                self.stores.sample(keys);
                self.reset |= self.panel.update(&AirframeKeys(keys), dt);
            } else {
                self.reset |= self.panel.update(keys, dt);
            }
        }
        let speed = self.playback_speed(elapsed, speed);
        let mut inputs = self.panel.inputs();
        let end = inputs.len();
        self.environment.append(&mut inputs);
        let weather = if self.team.is_some() {
            inputs[end..].to_vec()
        } else {
            Vec::new()
        };
        if let Some(port) = &self.session
            && port.control(Request {
                weather,
                stores: self.stores,
                inputs,
                speed,
                reset: self.reset,
                profile: self.profile,
            })
        {
            self.stores.consumed();
            self.awaiting_reset = self.reset;
            self.reset = false;
        }
        Ok(())
    }
}

pub fn drive(
    mut s: ResMut<Picker>,
    c: Res<Catalog>,
    mut state: ResMut<Runtime>,
    benchmark: Option<Res<super::benchmark::Benchmark>>,
    mut look: ResMut<Look>,
    time: Res<Time>,
    keys: Res<ButtonInput<KeyCode>>,
    mut pad: ResMut<super::pad::Pad>,
    scene: super::ready::Scene,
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
    let Ok((pose, links)) = subjects.single_mut() else {
        return;
    };
    if state.point != Some((s.point, s.fidelity)) {
        *state = Runtime {
            point: Some((s.point, s.fidelity)),
            last_reset: s.overlay.reset,
            ..default()
        };
    }
    if state.session.is_none() && state.message.is_empty() {
        let model = s.selected_fidelity(&c).map(|choice| choice.binding(source));
        state.start(
            &c,
            &s,
            model.as_ref().unwrap_or(source),
            &world.spawn_points[s.point],
            entity,
        );
    }
    if s.overlay.reset != state.last_reset {
        state.last_reset = s.overlay.reset;
        state.panel.reset();
        state.reset = true;
    }
    let local = !s.tuning.active() && benchmark.is_none() && s.formation.is_none();
    let loading = local
        && state.session.is_some()
        && state.launch.waiting(&scene).unwrap_or_else(|error| {
            state.session = None;
            state.message = error;
            false
        });
    state.profile = s.overlay.timeline || benchmark.is_some();
    let idle;
    let mut neutral;
    let mut buttons = if s.tuning.active() {
        idle = ButtonInput::default();
        neutral = super::pad::Pad::default();
        super::pad::Inputs(Keyboard(&idle), &mut neutral)
    } else {
        super::pad::Inputs(Keyboard(&keys), &mut pad)
    };
    if let Err(e) = state.update(
        pose,
        links,
        &mut look,
        &mut buttons,
        time.delta_secs_f64(),
        if s.tuning.active() {
            1.
        } else if loading || s.paused {
            0.
        } else {
            s.overlay.speed()
        },
    ) {
        error!("{e}");
        state.session = None;
        state.message = e;
    }
    if let Some(view) = state.impact_view(s.overlay.view, || s.camera_choice(&c).count) {
        s.overlay.view = view;
        s.overlay.camera_reset += 1;
    }
    if state.session.is_none() || (!loading && state.heading.is_some()) {
        state.startup = None;
    }
    if let Ok(mut label) = text.single_mut() {
        let mut message = state.status();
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

pub(super) fn body_pose(row: &[f64]) -> Result<Transform, String> {
    EntityPose::from_enu_row(1., 1., row)
        .and_then(|p| p.transform())
        .map_err(|e| e.to_string())
}

pub fn glb_pose(row: &[f64]) -> Result<Transform, String> {
    asset_pose(row, GLB_FORWARD)
}

pub(super) fn asset_pose(row: &[f64], yaw: f32) -> Result<Transform, String> {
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

impl LinkPoses {
    // Keep both buffers reusable and preserve Bevy's change tick on identical samples.
    pub(super) fn commit(&mut self, mut target: Mut<'_, Self>) {
        if self.0 != target.0 {
            std::mem::swap(self, &mut *target);
        }
    }
}

#[derive(Component)]
pub struct ArticulatedLink {
    owner: Entity,
    slot: usize,
    part: Part,
    parent: Option<usize>,
    parent_from_anchor: GlobalTransform,
}

impl ArticulatedLink {
    fn local_pose(&self, poses: &LinkPoses, scale: Vec3) -> Option<Transform> {
        let mut target = *poses.0.get(self.slot)?;
        if let Some(parent) = self.parent {
            target = relative_pose(poses.0.get(parent)?, target);
        }
        let mut local = GlobalTransform::from(target).reparented_to(&self.parent_from_anchor);
        local.scale = scale;
        Some(local)
    }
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
    transforms: Query<(&Transform, Option<&Name>)>,
) {
    if s.screen != Screen::Running {
        return;
    }
    let item = &c.entities[s.entity];
    let links = &item.links;
    if links.is_empty() {
        return;
    }
    for (entity, name) in &nodes {
        let (root, part) = link_part(name.as_str());
        if let Some(slot) = links.iter().position(|link| link == root)
            && let Some(owner) = parents.iter_ancestors(entity).find(|e| owners.contains(*e))
        {
            // glTF can place conversion nodes between an articulated link
            // and its driven parent. Resolve those fixed frames just once.
            let mut parent = None;
            let mut parent_from_anchor = GlobalTransform::IDENTITY;
            for ancestor in parents.iter_ancestors(entity).take_while(|e| *e != owner) {
                let Ok((local, ancestor_name)) = transforms.get(ancestor) else {
                    continue;
                };
                if let Some(index) =
                    ancestor_name.and_then(|n| links.iter().position(|s| s == n.as_str()))
                {
                    parent = Some(index);
                    break;
                }
                parent_from_anchor = GlobalTransform::from(*local) * parent_from_anchor;
            }
            commands.entity(entity).insert(ArticulatedLink {
                owner,
                slot,
                part,
                parent,
                parent_from_anchor,
            });
        }
    }
}
pub fn move_links(
    s: Res<Picker>,
    runtime: Res<Runtime>,
    owners: Query<(Ref<LinkPoses>, Has<Subject>)>,
    mut nodes: Query<(Ref<ArticulatedLink>, &mut Transform, &mut Visibility)>,
) {
    for (link, mut t, mut visibility) in &mut nodes {
        let Ok((poses, local)) = owners.get(link.owner) else {
            continue;
        };
        if matches!(link.part, Part::Link) {
            if (poses.is_changed() || link.is_changed() || t.is_changed())
                && let Some(pose) = link.local_pose(&poses, t.scale)
            {
                t.set_if_neq(pose);
            }
            continue;
        }
        let swept = local && !s.paused && runtime.motion.swept(link.slot);
        let visible = matches!(link.part, Part::Swept) == swept;
        if visible && t.scale != Vec3::ONE {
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
    fn idle_links_stay_clean_while_late_and_animated_parts_update() {
        let mut world = World::new();
        world.init_resource::<Picker>();
        world.init_resource::<Runtime>();
        let mut schedule = Schedule::default();
        schedule.add_systems(move_links);
        let pose = Transform::from_xyz(3., 1., -2.);
        let owner = world.spawn(LinkPoses(vec![pose])).id();
        let add = |world: &mut World, part| {
            let link = ArticulatedLink {
                owner,
                slot: 0,
                part,
                parent: None,
                parent_from_anchor: GlobalTransform::IDENTITY,
            };
            let initial = Transform::from_scale(Vec3::new(1., 1., 0.5));
            world.spawn((link, initial, Visibility::Inherited)).id()
        };
        let first = add(&mut world, Part::Link);
        let sharp = add(&mut world, Part::Sharp);
        schedule.run(&mut world);
        assert_eq!(world.get::<Transform>(sharp).unwrap().scale, Vec3::ONE);
        world.clear_trackers();
        let mut next = LinkPoses(vec![pose]);
        next.commit(world.get_mut::<LinkPoses>(owner).unwrap());
        let late = add(&mut world, Part::Link);
        schedule.run(&mut world);
        assert!(
            !world
                .entity(owner)
                .get_ref::<LinkPoses>()
                .unwrap()
                .is_changed()
        );
        for node in [first, sharp] {
            assert!(
                !world
                    .entity(node)
                    .get_ref::<Transform>()
                    .unwrap()
                    .is_changed()
            );
        }
        assert_eq!(
            world.get::<Transform>(late).unwrap().translation,
            pose.translation
        );
        let turn = Quat::from_rotation_z(0.5);
        next.0[0].rotation = turn;
        next.commit(world.get_mut::<LinkPoses>(owner).unwrap());
        schedule.run(&mut world);
        for node in [first, late] {
            let current = world.get::<Transform>(node).unwrap();
            assert!(current.rotation.abs_diff_eq(turn, 1e-5));
            assert_eq!(current.scale, Vec3::new(1., 1., 0.5));
        }
    }

    #[test]
    fn nozzle_motion_follows_the_focused_panel_without_rotating_the_body() {
        use super::super::{SimulationCamera, options::Options, volumes};
        use bevy::ecs::system::RunSystemOnce;
        use clap::Parser;

        let mut world = World::new();
        let mut item = Item::default();
        item.model = "RumPakStd.Entities.F16.F16".into();
        world.insert_resource(Catalog {
            host: Options::parse_from(["bevy"]).host,
            entities: vec![item],
            worlds: vec![],
        });
        let camera = world.spawn((SimulationCamera, Transform::IDENTITY)).id();
        let bank = Quat::from_rotation_z(1.2);
        let pose = [12., 35., 4., 1., 0., 0., 0.];
        let mut sample = |range: f32, power: f64, crash: f64, reduced: bool| {
            let flags = std::iter::once("bevy").chain(reduced.then_some("--reduced-motion"));
            let mut picker = Options::parse_from(flags)
                .picker(world.resource::<Catalog>())
                .unwrap();
            picker.screen = Screen::Running;
            world.insert_resource(picker);
            let panel = Panel::for_entity("F16").unwrap();
            let instruments = panel
                .readouts
                .iter()
                .map(|r| match r.output_name {
                    "jetIntensity" => power,
                    "crashTime" => crash,
                    _ => 0.,
                })
                .collect();
            world.insert_resource(Runtime {
                panel,
                instruments,
                time: 1.25,
                frame: Some((pose, vec![])),
                ..default()
            });
            let eye = Vec3::new(12. + range, 4., -35.);
            *world.get_mut::<Transform>(camera).unwrap() =
                Transform::from_translation(eye).with_rotation(bank);
            world.run_system_once(volumes::vibrate).unwrap();
            assert_eq!(world.resource::<Runtime>().frame.as_ref().unwrap().0, pose);
            let drawn = world.get::<Transform>(camera).unwrap();
            assert_eq!(drawn.translation, eye);
            bank.inverse() * drawn.rotation
        };
        let near = sample(30., 1., -1., false);
        let [pitch, yaw] =
            rumoca_lab::traffic::effects::jet_rotation([0.; 3], [30., 0., 0.], 1.25, 1., false);
        assert!(near.abs_diff_eq(
            Quat::from_rotation_x(pitch) * Quat::from_rotation_y(yaw),
            1e-6
        ));
        let cockpit = sample(5., 1., -1., false);
        assert!(cockpit.xyz().length() > 0. && cockpit.xyz().length() < near.xyz().length());
        assert!(sample(115., 1., -1., false).abs_diff_eq(Quat::IDENTITY, 1e-6));
        assert!(sample(30., 0., -1., false).abs_diff_eq(Quat::IDENTITY, 1e-6));
        assert!(sample(30., 1., 0., false).abs_diff_eq(Quat::IDENTITY, 1e-6));
        assert!(sample(5., 1., -1., true).abs_diff_eq(Quat::IDENTITY, 1e-6));
        assert!(sample(30., 1., -1., true).abs_diff_eq(Quat::IDENTITY, 1e-6));
    }

    #[test]
    fn native_flu_links_keep_the_modelica_body_axes() {
        let item: Item = serde_json::from_str(r#"{"visualization":{"linkFrame":"FLU"}}"#).unwrap();
        let pose = body_pose(&[0., 0., 0., 1., 0., 0., 0.]).unwrap();
        let frame = pose.rotation * item.link_rotation();
        assert!((frame * Vec3::X).abs_diff_eq(Vec3::X, 1e-5));
        assert!((frame * Vec3::Y).abs_diff_eq(Vec3::NEG_Z, 1e-5));
        assert!((frame * Vec3::Z).abs_diff_eq(Vec3::Y, 1e-5));
    }

    #[test]
    fn nested_rig_uses_the_parent_link_and_the_imported_axis_conversion() {
        let anchor = Transform::from_xyz(5., 1., -2.).with_rotation(Quat::from_rotation_y(0.45));
        let link = Transform::from_xyz(2., 3., 4.).with_rotation(Quat::from_rotation_x(0.2));
        let axis = Transform::from_rotation(Quat::from_rotation_x(-FRAC_PI_2));
        let binding = ArticulatedLink {
            owner: Entity::PLACEHOLDER,
            slot: 1,
            part: Part::Link,
            parent: Some(0),
            parent_from_anchor: axis.into(),
        };
        let local = binding
            .local_pose(&LinkPoses(vec![anchor, link]), Vec3::ONE)
            .unwrap();
        let result = anchor * axis * local;
        assert!(result.translation.abs_diff_eq(link.translation, 1.0e-5));
        assert!(result.rotation.angle_between(link.rotation).abs() < 1.0e-3);
    }

    #[test]
    fn pause_holds_the_clock_and_defers_the_automatic_reset() {
        let panel = Panel::for_entity("F16").unwrap();
        let mut instruments = vec![-1.; panel.readouts.len()];
        let crash = panel
            .readouts
            .iter()
            .position(|r| r.output_name == "crashTime")
            .unwrap();
        instruments[crash] = 6.;
        let mut state = Runtime {
            panel,
            instruments,
            time: 6.,
            ..default()
        };
        assert_eq!(state.impact_view(1, || 3), Some(0));
        assert_eq!(state.impact_view(0, || 3), None);
        assert_eq!(state.playback_speed(0.5, 2.), 0.);
        assert!(state.message.contains("2 s"));
        state.playback_speed(15., 0.);
        assert!(!state.reset);
        assert_eq!(state.time, 6.);
        state.playback_speed(2., 1.);
        assert!(state.reset);
        assert_eq!(state.impact_view(2, || 3), None);
        state.instruments[crash] = -1.;
        assert_eq!(state.impact_view(2, || 3), Some(1));
        assert_eq!(state.impact_view(1, || 3), None);
    }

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
