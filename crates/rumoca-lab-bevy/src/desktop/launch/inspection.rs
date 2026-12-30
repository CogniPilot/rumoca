//! Screen-space inspection of the committed simulation frame, above either renderer.
mod labels;
mod picker;
use super::{Picker, Screen, SimulationCamera, live::Runtime, overlay::Display};
use bevy::{
    asset::RenderAssetUsages,
    prelude::*,
    render::render_resource::{Extent3d, TextureDimension, TextureFormat},
};
use labels::{Tag, inspection_caption};
pub(super) use picker::part_menu;
use rumoca_lab::{
    actions::{Id, WAVE_KEY, WaveView, inspection_layer, wave_view},
    deck::{Image as Canvas, inspection},
    earth,
    paths::Set,
};

#[derive(Default)]
pub(super) struct Layer {
    display: Option<(Entity, Handle<Image>, Canvas)>,
    helmet: rumoca_lab::deck::helmet::Overlay,
    cursor: Option<Vec2>,
    drag: Option<Vec2>,
}

impl Layer {
    fn texture(&mut self, commands: &mut Commands, images: &mut Assets<Image>, size: [usize; 2]) {
        if self
            .display
            .as_ref()
            .is_some_and(|(_, _, c)| c.size() == size)
        {
            return;
        }
        if let Some((entity, ..)) = self.display.take() {
            commands.entity(entity).try_despawn();
        }
        let [w, h] = size;
        let image = images.add(Image::new(
            Extent3d {
                width: w as u32,
                height: h as u32,
                depth_or_array_layers: 1,
            },
            TextureDimension::D2,
            vec![0; 4 * w * h],
            TextureFormat::Rgba8UnormSrgb,
            RenderAssetUsages::default(),
        ));
        let entity = commands
            .spawn((
                Node {
                    position_type: PositionType::Absolute,
                    width: percent(100.),
                    height: percent(100.),
                    ..default()
                },
                GlobalZIndex(-1),
                Pickable::IGNORE,
                ImageNode::new(image.clone()),
            ))
            .id();
        self.display = Some((entity, image, Canvas::new(size)));
    }
}

type Tint = [u8; 4];
fn color(value: u32) -> Tint {
    let [_, r, g, b] = value.to_be_bytes();
    [r, g, b, 255]
}

fn marker(image: &mut Canvas, p: Vec2, tint: Tint, style: &inspection::Style) {
    let fill = if style.highlight > 0. { [255; 4] } else { tint };
    image.circle(p.x, p.y, style.radius / 2., style.radius, fill);
    image.circle(p.x, p.y, style.radius, style.edge, [20, 39, 55, 255]);
}

struct View<'a> {
    camera: &'a Camera,
    transform: &'a GlobalTransform,
    root: Transform,
    settings: &'a Display,
    cursor: Option<Vec2>,
    hits: inspection::Hits,
    labels: Vec<Tag>,
}

impl View<'_> {
    fn project(&self, position: Vec3) -> Option<Vec2> {
        self.camera.world_to_viewport(self.transform, position).ok()
    }

    fn solid(&self, image: &mut Canvas, row: [f64; 7]) {
        let point = |[x, y, z]: [f32; 3]| self.project(Vec3::new(x, z, -y));
        inspection::solid(row, |a, b| {
            if let (Some(p), Some(q)) = (point(a), point(b)) {
                image.line(p.to_array(), q.to_array(), 1.35, color(0xffdc69));
            }
        });
    }

    fn probes(&self, image: &mut Canvas, set: &Set, points: &[f32], readings: &[f32]) {
        let point =
            |[x, y, z]: [f32; 3]| self.project(self.root.transform_point(Vec3::new(x, z, -y)));
        for (strip, &gap) in points.chunks_exact(3 * set.knots).zip(readings) {
            let Some(&probe) = strip.first_chunk() else {
                continue;
            };
            inspection::sphere(probe, gap, |a, b, touching| {
                if let (Some(p), Some(q)) = (point(a), point(b)) {
                    let tint = color(if touching { 0xff8f32 } else { set.color });
                    image.line(p.to_array(), q.to_array(), 1.5, tint);
                }
            });
        }
    }

    fn inspect(
        &mut self,
        image: &mut Canvas,
        lines: &Set,
        points: &[f32],
        selected: Option<(&str, usize)>,
    ) {
        let (points, readings) = points.split_at(lines.strips * lines.knots * 3);
        if lines.layer == "collisionShapes" {
            self.probes(image, lines, points, readings);
        }
        let rows: Vec<_> = points
            .chunks_exact(3)
            .map(|p| self.project(self.root.transform_point(Vec3::new(p[0], p[2], -p[1]))))
            .collect();
        let grid = lines.layout == "grid";
        let tint = color(lines.color);
        let stripe = color(lines.alternate);
        for (j, &point) in rows.iter().enumerate() {
            let Some(p) = point else {
                continue;
            };
            let row = j / lines.knots;
            let alt = if grid {
                row > 0 && row + 1 < lines.strips
            } else {
                row % 2 == 1
            };
            if j % lines.knots > 0
                && let Some(q) = rows[j - 1]
            {
                let color = if alt { stripe } else { tint };
                image.line(q.to_array(), p.to_array(), 2., color);
                if lines.layout == "vectors"
                    && (j + 1) % lines.knots == 0
                    && let Some(head) = inspection::arrow((p - q).to_array())
                {
                    for offset in head {
                        image.line(
                            p.to_array(),
                            (p + Vec2::from_array(offset)).to_array(),
                            2.,
                            color,
                        );
                    }
                }
            }
            if lines.layout == "vectors" && j % lines.knots != 0 {
                continue;
            }
            if grid
                && row > 0
                && let Some(q) = rows[j - lines.knots]
            {
                image.line(q.to_array(), p.to_array(), 1.65, tint);
            }
            let key = (lines.caption, j);
            let near = self
                .cursor
                .is_some_and(|c| self.hits.push(key, (c - p).to_array()));
            let style = inspection::style(row, grid, false, false);
            let tint = if style.stripe > 0. { stripe } else { tint };
            marker(image, p, tint, &style);
            if near || selected == Some(key) || self.settings.layer(Id::PartLabels) {
                self.labels.push(Tag {
                    position: p,
                    key,
                    tint,
                    caption: inspection_caption(lines, readings, row, j % lines.knots),
                    measured: !readings.is_empty(),
                });
            }
        }
    }

    fn waves(
        &self,
        image: &mut Canvas,
        surface: &rumoca_lab::water::Surface,
        mode: earth::WaveLayer,
    ) {
        let stroke = match mode {
            earth::WaveLayer::Swell => WAVE_KEY.swell.rgba,
            earth::WaveLayer::Wind => WAVE_KEY.wind.rgba,
            earth::WaveLayer::Combined => WAVE_KEY.surface.rgba,
        };
        let mut points = [[0.; 3]; earth::WAVE_POINTS];
        let enu = |p: Vec3| [f64::from(p.x), -f64::from(p.z)];
        if earth::inspect_water(
            &surface.clone().packed()[..earth::WAVE_INPUTS],
            enu(self.root.translation),
            enu(self.transform.translation()),
            mode,
            &mut points,
        )
        .is_none()
        {
            return;
        }
        self.grid(image, &points, earth::WAVE_SIDE, stroke);
    }

    fn wake(&self, image: &mut Canvas, surface: &rumoca_lab::water::Surface, mode: WaveView) {
        let p = self.root.translation;
        let center = [f64::from(p.x), -f64::from(p.z)];
        let tide = f64::from(surface.tide);
        let mut points = [[0.; 3]; earth::WAKE_POINTS];
        let Some(range) = earth::inspect_wake(&surface.wake, center, tide, &mut points) else {
            return;
        };
        let mut lines = Vec::new();
        if mode.contours {
            if earth::wake_contours(&points, earth::WAKE_SIDE, tide, &mut lines).is_some() {
                self.segments(image, &lines, true);
            }
        } else {
            self.grid(image, &points, earth::WAKE_SIDE, WAVE_KEY.near.rgba);
            if earth::wake_sources(&surface.wake, center, tide, &mut lines).is_some() {
                self.segments(image, &lines, false);
            }
        }
        labels::wake_key(image, range, mode);
    }

    fn segments(&self, image: &mut Canvas, lines: &[[f32; 7]], contours: bool) {
        for &[x, y, z, u, v, w, value] in lines {
            let Some(a) = self.project(rumoca_adapter_bevy::enu_vector([x, y, z])) else {
                continue;
            };
            let Some(b) = self.project(rumoca_adapter_bevy::enu_vector([u, v, w])) else {
                continue;
            };
            let tint = match (contours, value > 0.) {
                (true, true) => WAVE_KEY.crest.rgba,
                (true, false) => WAVE_KEY.trough.rgba,
                (false, true) => WAVE_KEY.source.rgba,
                (false, false) => WAVE_KEY.sink.rgba,
            };
            image.line(
                a.to_array(),
                b.to_array(),
                if contours { 1.6 } else { 2. },
                tint,
            );
            if !contours {
                let c = a.midpoint(b);
                image.circle(c.x, c.y, 1.3, 2., tint);
            }
        }
    }

    fn grid(&self, image: &mut Canvas, points: &[[f32; 3]], side: usize, stroke: Tint) {
        let points: Vec<_> = points
            .iter()
            .map(|&p| self.project(rumoca_adapter_bevy::enu_vector(p)))
            .collect();
        for (i, &point) in points.iter().enumerate() {
            let Some(p) = point else {
                continue;
            };
            for stride in [1, side] {
                if i < stride || (stride == 1 && i % side == 0) {
                    continue;
                }
                if let Some(q) = points[i - stride] {
                    image.line(q.to_array(), p.to_array(), 1., stroke);
                }
            }
        }
    }
}

pub(super) fn update(
    mut commands: Commands,
    mut s: ResMut<Picker>,
    live: Res<Runtime>,
    look: Res<super::view::Look>,
    camera: Single<(&Camera, &GlobalTransform), With<SimulationCamera>>,
    window: Single<&Window>,
    buttons: Res<ButtonInput<MouseButton>>,
    mut images: ResMut<Assets<Image>>,
    mut layer: Local<Layer>,
) {
    let Some(root) = live
        .body()
        .filter(|_| s.screen == Screen::Running && (s.overlay.physics || live.team.is_some()))
    else {
        if let Some((id, ..)) = layer.display.take() {
            commands.entity(id).try_despawn();
        }
        layer.drag = None;
        return;
    };
    let size = [window.width() as usize, window.height() as usize];
    if size.contains(&0) {
        return;
    }
    layer.texture(&mut commands, &mut images, size);
    layer.cursor = window.cursor_position();
    let Layer {
        display,
        helmet,
        drag,
        cursor,
        ..
    } = &mut *layer;
    let Some((_, handle, image)) = display else {
        return;
    };
    let mut selected = live
        .controls()
        .and_then(|panel| s.overlay.visible_part(panel));
    let mut view = View {
        root,
        settings: &s.overlay,
        camera: camera.0,
        transform: camera.1,
        cursor: *cursor,
        hits: default(),
        labels: vec![],
    };
    image.clear([0; 4]);
    if !s.overlay.physics
        && let Some(team) = &live.team
    {
        super::combat::visor::draw(
            image,
            &live,
            team,
            camera.0,
            camera.1,
            look.onboard(),
            helmet,
        );
        upload(&mut images, handle, image);
        return;
    }
    let mut traces = false;
    if view.settings.layer(Id::WaterGrid)
        && let Some(surface) = &live.surface
    {
        let hulls = live.controls().is_some_and(|p| {
            p.paths.iter().any(|s| {
                inspection_layer(s.layer).is_some_and(|layer| !layer.sample_mode.is_empty())
            })
        });
        let mode = wave_view(view.settings.preferences.value(Id::WaveLayer));
        if let Some(fields) = mode.scope(hulls, !surface.wake.is_empty()) {
            traces = fields.samples;
            if fields.wind {
                view.waves(image, surface, earth::WaveLayer::Wind);
            }
            if fields.swell {
                view.waves(image, surface, earth::WaveLayer::Swell);
            }
            if fields.near || fields.contours {
                view.wake(image, surface, fields);
            }
        } else {
            view.waves(image, surface, earth::WaveLayer::Combined);
        }
    }
    if view.settings.layer(Id::WorldCollisionShapes) {
        for &row in &live.boxes {
            view.solid(image, row);
        }
    }
    let mut offset = 0;
    if let Some(panel) = live.controls() {
        for set in panel.paths {
            let end = offset + set.width();
            let visible = inspection_layer(set.layer).is_some_and(|layer| {
                layer
                    .display(
                        false,
                        view.settings.physics,
                        view.settings.layer(layer.toggle),
                        traces,
                    )
                    .visible
            });
            if visible && let Some(points) = live.points.get(offset..end) {
                view.inspect(image, set, points, selected);
            }
            offset = end;
        }
    }
    if buttons.just_pressed(MouseButton::Left) {
        *drag = cursor.filter(|_| s.overlay.section.is_none());
    }
    if buttons.just_released(MouseButton::Left)
        && let (Some(start), Some(end)) = (drag.take(), *cursor)
        && inspection::tap((end - start).to_array())
        && s.overlay.section.is_none()
    {
        selected = view.hits.pick(selected);
    }
    view.annotate(image, selected);
    if selected != s.overlay.part {
        s.overlay.part = selected;
    }
    upload(&mut images, handle, image);
}
fn upload(images: &mut Assets<Image>, handle: &Handle<Image>, image: &mut Canvas) {
    if let Some(mut texture) = images.get_mut(handle)
        && let Some(bytes) = texture.data.as_mut()
    {
        std::mem::swap(bytes, &mut image.rgba);
    }
}
