//! Extract only changed command lists. Their colour attachment is the cockpit material.
use super::Display;
use bevy::{
    asset::RenderAssetUsages,
    image::{ImageSampler, ImageSamplerDescriptor},
    prelude::*,
    render::{
        Extract, ExtractSchedule, Render, RenderApp, RenderSystems,
        render_asset::RenderAssets,
        render_resource::*,
        renderer::{RenderDevice, RenderQueue},
        texture::GpuImage,
    },
};
use std::collections::BTreeMap;

mod gpu;
mod pipeline;
#[cfg(test)]
mod tests;

const FORMAT: TextureFormat = TextureFormat::Rgba8Unorm;
const SRGB: TextureFormat = TextureFormat::Rgba8UnormSrgb;
const LEVELS: usize = 3;
type Picture = AssetId<Image>;

#[derive(Default, Clone)]
pub(super) struct Background {
    pub turn: [f32; 2],
    pub shade: [f32; 4],
    pub clear: [f32; 4],
    pub levels: [f32; 2],
    pub video: Option<Picture>,
    pub tiles: Vec<(Picture, [f32; 4])>,
}

#[derive(Default)]
struct Commands {
    background: Background,
    marks: Vec<u8>,
    ray: Option<(Picture, u32)>,
    dirty: bool,
    live: bool,
}

#[derive(Default, Resource)]
struct DrawLists(BTreeMap<Picture, Commands>);

pub(super) fn register(app: &mut App) {
    app.sub_app_mut(RenderApp)
        .init_resource::<DrawLists>()
        .add_systems(ExtractSchedule, extract)
        .add_systems(
            Render,
            render
                .after(RenderSystems::PrepareAssets)
                .before(RenderSystems::Render),
        );
}

fn extract(
    displays: Extract<Query<Ref<Display>>>,
    layers: Extract<Res<rumoca_lab_bevy::renderer::TextureLayers>>,
    mut lists: ResMut<DrawLists>,
) {
    for display in &displays {
        let id = display.texture.id();
        let list = lists.0.entry(id).or_default();
        list.live = true;
        let ray = layers.target(id);
        if list.ray != ray {
            list.ray = ray;
            list.dirty |= ray.is_some();
        }
        if !display.is_changed() {
            continue;
        }
        list.dirty = true;
        list.background.clone_from(&display.background);
        list.marks.clear();
        list.marks.extend_from_slice(display.labels.display_data());
        list.marks.extend_from_slice(display.canvas.display_data());
    }
    lists.0.retain(|_, list| std::mem::take(&mut list.live));
}

#[derive(Default)]
struct Renderer {
    pipelines: Option<pipeline::Pipelines>,
    sheets: BTreeMap<Picture, gpu::Sheet>,
}

fn render(
    mut renderer: Local<Renderer>,
    mut lists: ResMut<DrawLists>,
    images: Res<RenderAssets<GpuImage>>,
    device: Res<RenderDevice>,
    queue: Res<RenderQueue>,
) {
    let Renderer { pipelines, sheets } = &mut *renderer;
    sheets.retain(|id, _| lists.0.contains_key(id));
    if !lists.0.values().any(|list| list.dirty) {
        return;
    }
    let mut pass = gpu::Pass::new(
        &device,
        &queue,
        &images,
        pipelines.get_or_insert_with(|| pipeline::Pipelines::new(&device)),
    );
    for (id, list) in &mut lists.0 {
        if !list.dirty {
            continue;
        }
        let Some(image) = images.get(*id) else {
            continue;
        };
        let sheet = sheets
            .entry(*id)
            .or_insert_with(|| gpu::Sheet::new(&pass, &image.texture));
        list.dirty = !sheet.draw(&mut pass, list);
    }
    pass.submit();
}

pub(super) fn target([width, height]: [usize; 2]) -> Image {
    let mut image = Image::new_uninit(
        Extent3d {
            width: width as u32,
            height: height as u32,
            depth_or_array_layers: 1,
        },
        TextureDimension::D2,
        SRGB,
        RenderAssetUsages::default(),
    );
    image.texture_descriptor.usage =
        TextureUsages::TEXTURE_BINDING | TextureUsages::RENDER_ATTACHMENT;
    // Display commands carry sRGB octets. Draw to a raw view and let the material
    // sample the regular sRGB view, so there is exactly one linearization.
    image.texture_descriptor.view_formats = &[FORMAT];
    image
}

pub(super) fn blank(size: [usize; 2]) -> Image {
    let mut image = target(size);
    image.sampler = ImageSampler::Descriptor(ImageSamplerDescriptor {
        anisotropy_clamp: 4,
        ..ImageSamplerDescriptor::linear()
    });
    image.texture_descriptor.mip_level_count = LEVELS as u32;
    image
}
