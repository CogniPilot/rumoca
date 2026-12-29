use super::{Meter, Picker};
use bevy::{
    asset::RenderAssetUsages,
    prelude::*,
    render::render_resource::{Extent3d, TextureDimension, TextureFormat},
    ui::widget::NodeImageMode,
};
use rumoca_lab::actions::{PHASES, Phase, PhaseStyle, TIMELINE};
use rumoca_lab::timing::TimingPeak;

#[derive(Component)]
pub struct Swatch(pub Phase);
#[derive(Component)]
pub struct Share(pub usize, pub Phase);
#[derive(Component)]
pub struct Peak(pub usize);

pub(super) fn rgb(value: u32) -> Color {
    let [_, r, g, b] = value.to_be_bytes();
    Color::srgb_u8(r, g, b)
}

fn texture(style: &PhaseStyle) -> Image {
    let rgba = (0..12)
        .flat_map(|y| (0..48).flat_map(move |x| style.pixel(x, y)))
        .collect();
    Image::new(
        Extent3d {
            width: 48,
            height: 12,
            depth_or_array_layers: 1,
        },
        TextureDimension::D2,
        rgba,
        TextureFormat::Rgba8UnormSrgb,
        RenderAssetUsages::default(),
    )
}

pub fn paint(
    mut commands: Commands,
    mut images: ResMut<Assets<Image>>,
    mut tiles: Local<Vec<Handle<Image>>>,
    added: Query<(Entity, &Swatch), Added<Swatch>>,
) {
    for (entity, style) in &added {
        if tiles.is_empty() {
            tiles.extend(PHASES.iter().map(|phase| images.add(texture(phase))));
        }
        commands.entity(entity).insert(ImageNode {
            image_mode: NodeImageMode::Tiled {
                tile_x: true,
                tile_y: true,
                stretch_value: 1.,
            },
            ..ImageNode::new(tiles[style.0 as usize].clone())
        });
    }
}

pub fn update(
    meter: Res<Meter>,
    state: Res<Picker>,
    mut bars: Query<(&mut Node, Option<&Share>, Option<&Peak>), Or<(With<Share>, With<Peak>)>>,
) {
    if !meter.redraw && !state.is_changed() {
        return;
    }
    for (mut node, share, peak) in &mut bars {
        if let Some(Share(row, phase)) = share {
            let width = meter.lanes[*row]
                .selected
                .map_or(0., |m| m.segment(*phase).percent);
            node.width = percent(width as f32);
        }
        if let Some(Peak(row)) = peak {
            let mark = TimingPeak {
                ratio: meter.lanes[*row].peak_ratio.into(),
                limitPercent: 99.,
            }
            .project();
            node.display = if mark.visible > 0. {
                Display::Flex
            } else {
                Display::None
            };
            node.left = percent(mark.marker as f32);
        }
    }
}

pub(super) fn bar(p: &mut ChildSpawnerCommands, index: usize) {
    p.spawn((
        Node {
            width: percent(100),
            height: px(12),
            overflow: Overflow::clip(),
            ..default()
        },
        BackgroundColor(rgb(TIMELINE.idle_color)),
    ))
    .with_children(|p| {
        for phase in PHASES {
            p.spawn((
                Node {
                    width: px(0),
                    height: percent(100),
                    flex_shrink: 0.,
                    ..default()
                },
                Share(index, phase.phase),
                Swatch(phase.phase),
            ));
        }
        p.spawn((
            Node {
                position_type: PositionType::Absolute,
                width: px(3),
                height: percent(100),
                display: Display::None,
                ..default()
            },
            BackgroundColor(Color::WHITE),
            Peak(index),
        ));
    });
}
