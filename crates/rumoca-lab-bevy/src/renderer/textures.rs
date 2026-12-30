use bevy::{
    asset::RenderAssetUsages,
    image::{ImageAddressMode, ImageSampler, ImageSamplerDescriptor},
    prelude::*,
    render::render_resource::{Extent3d, TextureDimension, TextureFormat, TextureUsages},
};
use std::collections::BTreeMap;

const SIDE: u32 = 256;
const LAYER_BYTES: usize = (SIDE * SIDE * 4) as usize;
const MAX_LAYERS: usize = 256;

/// Writable slices in the active ray texture array, keyed by the live material image.
#[derive(Default, Resource)]
pub struct TextureLayers {
    array: Option<AssetId<Image>>,
    live: BTreeMap<AssetId<Image>, u32>,
}

impl TextureLayers {
    pub fn target(&self, source: AssetId<Image>) -> Option<(AssetId<Image>, u32)> {
        Some((self.array?, *self.live.get(&source)?))
    }
}

pub(super) struct Textures {
    layers: BTreeMap<AssetId<Image>, u32>,
    live: BTreeMap<AssetId<Image>, u32>,
    rgba: Vec<u8>,
}

impl Default for Textures {
    fn default() -> Self {
        Self { layers: BTreeMap::new(), live: BTreeMap::new(), rgba: vec![255; LAYER_BYTES] }
    }
}

impl Textures {
    pub fn len(&self) -> usize { self.layers.len() }

    pub fn destinations(&self, array: AssetId<Image>) -> TextureLayers {
        TextureLayers { array: Some(array), live: self.live.clone() }
    }

    pub fn layer(&mut self, texture:Option<&Handle<Image>>, assets:&Assets<Image>) -> u32 {
        let Some(key) = texture else {return 0};
        if let Some(&layer) = self.layers.get(&key.id()) {return layer;}
        let Some(source) = assets.get(key) else {return 0};
        let layer = self.rgba.len()/LAYER_BYTES;
        if layer == MAX_LAYERS {
            warn_once!("The ray tracer texture array is full. Using material colors for remaining textures.");
            return 0;
        }
        if source.data.is_none() {
            let desc = &source.texture_descriptor;
            if !desc.usage.contains(TextureUsages::RENDER_ATTACHMENT)
                || !desc.view_formats.contains(&TextureFormat::Rgba8Unorm)
            {
                return 0;
            }
            self.rgba.resize(self.rgba.len() + LAYER_BYTES, 0);
            self.live.insert(key.id(), layer as u32);
            self.layers.insert(key.id(), layer as u32);
            return layer as u32;
        }
        let Ok(image) = source.clone().try_into_dynamic() else {
            self.layers.insert(key.id(),0);
            return 0;
        };
        self.rgba.extend(image.thumbnail_exact(SIDE,SIDE).into_rgba8().into_raw());
        self.layers.insert(key.id(),layer as u32);
        layer as u32
    }

    pub fn array(&self) -> Image {
        let mut rgba = self.rgba.clone();
        // WebGPU infers a 2D view for an array with just one layer.
        if rgba.len() == LAYER_BYTES { rgba.resize(LAYER_BYTES * 2, 255); }
        let size = Extent3d {width:SIDE, height:SIDE, depth_or_array_layers:(rgba.len()/LAYER_BYTES) as u32};
        let mut image = Image::new(size, TextureDimension::D2, rgba,
            TextureFormat::Rgba8UnormSrgb, RenderAssetUsages::default());
        if !self.live.is_empty() {
            image.texture_descriptor.usage |= TextureUsages::RENDER_ATTACHMENT;
            image.texture_descriptor.view_formats = &[TextureFormat::Rgba8Unorm];
        }
        image.sampler = ImageSampler::Descriptor(ImageSamplerDescriptor {
            address_mode_u: ImageAddressMode::Repeat,
            address_mode_v: ImageAddressMode::Repeat,
            ..ImageSamplerDescriptor::linear()
        });
        image
    }
}
