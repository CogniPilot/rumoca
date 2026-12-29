//! Attach the generated display bus to the controlled model's named glTF surfaces.
use super::{Catalog, Picker, Screen, SimulationCamera, live::Runtime, view::Subject};
use bevy::prelude::*;
use rumoca_lab::deck::{Deck, DisplayCache, Image as Canvas, SURFACES, Surface};

mod captions;
mod chart;
mod feed;
mod lighting;
mod switches;

pub(super) fn register(app: &mut App) {
    use super::{live, pad};
    texture::register(app);
    captions::register(app);
    feed::register(app);
    app.init_resource::<Instruments>()
        .add_systems(
            Update,
            switches::input.after(pad::release).before(live::drive),
        )
        .add_systems(Update, switches::lights.after(live::drive))
        .add_systems(Update, lighting::update.after(super::weather::update))
        .add_systems(
            PostUpdate,
            (bind, draw)
                .chain()
                .before(rumoca_lab_bevy::renderer::MaterialSync),
        );
}
mod texture;

use switches::Face;
enum Part {
    Equipment(Face),
    Display(Surface),
}

#[derive(Component)]
struct Display {
    surface: Surface,
    canvas: Canvas,
    labels: Canvas,
    background: texture::Background,
    texture: Handle<Image>,
    material: Handle<StandardMaterial>,
}

fn part(
    entity: Entity,
    names: &Query<&Name>,
    parents: &Query<&ChildOf>,
    subject: Entity,
) -> Option<Part> {
    let mut found = None;
    for node in std::iter::once(entity).chain(parents.iter_ancestors(entity)) {
        if node == subject {
            return found;
        }
        if found.is_none()
            && let Ok(name) = names.get(node)
        {
            found = Face::named(name.as_str()).map(Part::Equipment).or_else(|| {
                SURFACES
                    .iter()
                    .copied()
                    .find(|s| s.name() == name.as_str())
                    .map(Part::Display)
            });
        }
    }
    None
}

fn bind(
    mut commands: Commands,
    mut state: ResMut<Instruments>,
    nodes: Query<(Entity, &MeshMaterial3d<StandardMaterial>, &Transform), Added<Mesh3d>>,
    names: Query<&Name>,
    parents: Query<&ChildOf>,
    subject: Query<Entity, With<Subject>>,
    mut images: ResMut<Assets<Image>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    let Ok(owner) = subject.single() else {
        return;
    };
    for (entity, original, pose) in &nodes {
        let surface = match part(entity, &names, &parents, owner) {
            None => continue,
            Some(Part::Display(surface)) => surface,
            Some(Part::Equipment(face)) => {
                switches::Switch::install(
                    face,
                    commands.entity(entity),
                    original,
                    pose,
                    &mut materials,
                );
                continue;
            }
        };
        // A newly attached surface has no cached pixels, even if its controls
        // match an earlier installation on the same aircraft.
        state.changed = true;
        let texture = images.add(texture::blank(surface.size()));
        let material = materials.add(StandardMaterial {
            base_color_texture: Some(texture.clone()),
            alpha_mode: if surface.transparent() {
                AlphaMode::Blend
            } else {
                AlphaMode::Opaque
            },
            unlit: true,
            cull_mode: None,
            ..default()
        });
        commands.entity(entity).insert((
            MeshMaterial3d(material.clone()),
            Display {
                surface,
                canvas: Canvas::display_list(surface.size()),
                labels: Canvas::display_list(surface.size()),
                background: default(),
                texture,
                material,
            },
        ));
    }
}

#[derive(Default, Resource)]
pub(super) struct Instruments {
    owner: Option<Entity>,
    panel: Deck,
    displays: DisplayCache,
    attached: bool,
    changed: bool,
    painted: [f64; 2],
    chart: chart::Backdrop,
    feed: feed::CameraFeed,
}

impl Instruments {
    pub(super) fn light_levels(&self) -> [f32; 2] {
        if self.attached && self.owner.is_some() {
            self.panel.light_levels()
        } else {
            [0.; 2]
        }
    }

    pub(super) fn receiving(&self, team: u8) -> bool {
        self.panel.receiving(team)
    }
    fn reset(&mut self, subject: Entity) {
        self.panel = Deck::default();
        self.displays = DisplayCache::default();
        self.owner = Some(subject);
        self.changed = true;
        self.painted = [0.; 2];
        self.chart = chart::Backdrop::default();
        self.feed = feed::CameraFeed::default();
    }
}

fn draw(
    mut state: ResMut<Instruments>,
    mut screens: Query<(&mut Display, &mut Visibility)>,
    subject: Query<(Entity, &Transform), With<Subject>>,
    camera: Single<&Transform, With<SimulationCamera>>,
    runtime: Res<Runtime>,
    time: Res<Time<Real>>,
    picker: Res<Picker>,
    catalog: Res<Catalog>,
    server: Res<AssetServer>,
    sensor: Single<&feed::Sensor>,
    mut materials: ResMut<Assets<StandardMaterial>>,
) {
    let captured = state.feed.view.take().is_some();
    if screens.is_empty() || picker.screen != Screen::Running {
        return;
    }
    let Ok((owner, body)) = subject.single() else {
        return;
    };
    if state.owner != Some(owner) {
        state.reset(owner);
    }
    let mut body = *body;
    body.rotation *= Quat::from_rotation_y(-catalog.entities[picker.entity].link_yaw());
    let now = time.elapsed_secs_f64() * 1000.;
    let eye = body.rotation.inverse() * (camera.translation - body.translation);
    let changed = state.changed;
    let [active, due, all] = state.deadlines(eye, &runtime, now);
    for (mut display, mut visibility) in &mut screens {
        visibility.set_if_neq(if active {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        });
        // The camera's render pass ran after the preceding composition. Refresh
        // that layer immediately without waiting another panel period.
        if captured && display.background.video.is_some() {
            display.set_changed();
        }
    }
    if !due {
        return;
    }
    let world = &catalog.worlds[picker.world];
    let position = Vec2::new(body.translation.x, -body.translation.z);
    let read = |key: &str| runtime.read(key).unwrap_or_default();
    let distance = rumoca_lab::deck::chart_distance(position.into());
    let Instruments {
        panel,
        displays,
        chart,
        feed,
        ..
    } = &mut *state;
    panel.update(&read);
    let layers = displays.compose(panel, &read, all, changed);
    if layers.iter().any(|layer| layer.video) {
        let quality = picker
            .overlay
            .preferences
            .value(rumoca_lab::actions::Id::Quality);
        feed.mount(body, now, quality == "low");
    }
    for (mut display, _) in &mut screens {
        let layer = layers[display.surface as usize];
        if !layer.paint {
            continue;
        }
        let Display {
            surface,
            canvas,
            labels,
            background,
            material,
            ..
        } = &mut *display;
        panel.render(*surface, canvas, &read, distance);
        labels.clear([0; 4]);
        *background = texture::Background::default();
        if layer.chart
            && let Some(side) = surface.side()
        {
            let view = panel.screens[side].chart_view(distance, &read);
            *background = chart.paint(labels, world, &server, position, view);
        } else if layer.video {
            background.video = Some(sensor.0.id());
            background.levels = [panel.gain, panel.contrast];
        }
        let b = layer.brightness;
        let color = Color::linear_rgb(b, b, b);
        if materials
            .get(&*material)
            .is_some_and(|m| m.base_color != color)
            && let Some(mut m) = materials.get_mut(&*material)
        {
            m.base_color = color;
        }
    }
}

impl Instruments {
    fn deadlines(&mut self, eye: Vec3, runtime: &Runtime, now: f64) -> [bool; 3] {
        let available = runtime.controls().is_some() && runtime.read("hudHeading").is_some();
        let Ok(sample) = rumoca_lab::deck::display_frame(&[
            eye.x.into(),
            eye.y.into(),
            eye.z.into(),
            available.into(),
            runtime.read("crashTime").unwrap_or(-1.).into(),
            1.,
            self.changed.into(),
            now,
            self.painted[0],
            self.painted[1],
        ]) else {
            return [false; 3];
        };
        let [active, due, all] = sample[..] else {
            return [false; 3];
        };
        self.changed = active <= 0.;
        if due > 0. {
            self.painted[0] = now;
        }
        if all > 0. {
            self.painted[1] = now;
        }
        [active > 0., due > 0., all > 0.]
    }
}
