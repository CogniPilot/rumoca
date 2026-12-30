//! Mip chains for static scene textures. Dynamic instrument surfaces own their own updates.

use bevy::{
    image::ImageFilterMode,
    prelude::*,
    render::render_resource::{TextureDimension, TextureFormat},
};
use std::sync::LazyLock;

#[cfg(feature = "desktop")]
pub(crate) fn loaded(
    meshes: Query<&MeshMaterial3d<StandardMaterial>, Added<bevy::gltf::GltfMaterialName>>,
    materials: Res<Assets<StandardMaterial>>,
    mut images: ResMut<Assets<Image>>,
) {
    for handle in &meshes {
        let Some(material) = materials.get(handle) else {
            continue;
        };
        let maps = [
            material.base_color_texture.as_ref(),
            material.normal_map_texture.as_ref(),
            material.metallic_roughness_texture.as_ref(),
            material.emissive_texture.as_ref(),
            material.occlusion_texture.as_ref(),
        ];
        for map in maps.into_iter().flatten() {
            let Some(image) = images.get(map) else {
                continue;
            };
            if eligible(image)
                && let Some(mut image) = images.get_mut(map)
            {
                generate(&mut image);
            }
        }
    }
}

fn eligible(image: &Image) -> bool {
    let desc = &image.texture_descriptor;
    let size = desc.size;
    desc.dimension == TextureDimension::D2
        && desc.mip_level_count == 1
        && desc.sample_count == 1
        && size.depth_or_array_layers == 1
        && size.width.min(size.height) > 0
        && size.width.max(size.height) >= 64
        && matches!(
            desc.format,
            TextureFormat::Rgba8UnormSrgb | TextureFormat::Rgba8Unorm
        )
        && image
            .data
            .as_ref()
            .is_some_and(|data| data.len() == size.width as usize * size.height as usize * 4)
        && !matches!(&image.sampler, bevy::image::ImageSampler::Descriptor(s)
            if s.min_filter == ImageFilterMode::Nearest || s.mag_filter == ImageFilterMode::Nearest)
}

pub(crate) fn generate(image: &mut Image) {
    if !eligible(image) {
        return;
    }
    let Some(data) = image.data.as_mut() else {
        return;
    };
    let desc = &mut image.texture_descriptor;
    let mut w = desc.size.width as usize;
    let mut h = desc.size.height as usize;
    let lut = if desc.format.is_srgb() {
        &*SRGB
    } else {
        &*LINEAR
    };
    data.reserve(data.len() / 3 + 64);
    let mut offset = 0;
    while w > 1 || h > 1 {
        let (nw, nh) = ((w / 2).max(1), (h / 2).max(1));
        let end = data.len();
        data.resize(end + nw * nh * 4, 0);
        let (all, level) = data.split_at_mut(end);
        shrink(&all[offset..], level, w, h, lut);
        offset = end;
        w = nw;
        h = nh;
        desc.mip_level_count += 1;
    }
    let sampler = image.sampler.get_or_init_descriptor();
    sampler.mipmap_filter = ImageFilterMode::Linear;
    sampler.anisotropy_clamp = sampler.anisotropy_clamp.max(4);
}

struct Transfer {
    decode: [u32; 256],
    encode: [u8; 4096],
}

static SRGB: LazyLock<Transfer> = LazyLock::new(|| Transfer {
    decode: std::array::from_fn(|i| {
        (Srgba::gamma_function(i as f32 / 255.) * 4095.).round() as u32
    }),
    encode: std::array::from_fn(|i| {
        (Srgba::gamma_function_inverse(i as f32 / 4095.) * 255.).round() as u8
    }),
});
static LINEAR: LazyLock<Transfer> = LazyLock::new(|| Transfer {
    decode: std::array::from_fn(|i| i as u32),
    encode: std::array::from_fn(|i| i as u8),
});

fn opaque_quad(top: &[u8], bottom: &[u8], pixel: &mut [u8], lut: &Transfer) -> bool {
    if top[3] & top[7] & bottom[3] & bottom[7] != 255 {
        return false;
    }
    for c in 0..3 {
        let sum = lut.decode[top[c] as usize]
            + lut.decode[top[c + 4] as usize]
            + lut.decode[bottom[c] as usize]
            + lut.decode[bottom[c + 4] as usize];
        pixel[c] = lut.encode[((sum + 2) / 4) as usize];
    }
    pixel[3] = 255;
    true
}

fn shrink(source: &[u8], level: &mut [u8], width: usize, height: usize, lut: &Transfer) {
    let out_width = (width / 2).max(1);
    let out_height = (height / 2).max(1);
    for (y, line) in level.chunks_exact_mut(out_width * 4).enumerate() {
        let rows = if y + 1 == out_height {
            height - 2 * y
        } else {
            2
        };
        for (x, pixel) in line.chunks_exact_mut(4).enumerate() {
            let cols = if x + 1 == out_width { width - 2 * x } else { 2 };
            let start = (2 * y * width + 2 * x) * 4;
            if cols == 2
                && rows == 2
                && opaque_quad(&source[start..], &source[start + width * 4..], pixel, lut)
            {
                continue;
            }
            let mut color = [0u32; 3];
            let mut alpha = 0;
            for j in 0..rows {
                let row = start + j * width * 4;
                for p in source[row..row + 4 * cols].chunks_exact(4) {
                    let a = u32::from(p[3]);
                    alpha += a;
                    for c in 0..3 {
                        color[c] += lut.decode[p[c] as usize] * a;
                    }
                }
            }
            let count = (rows * cols) as u32;
            pixel[3] = ((alpha + count / 2) / count) as u8;
            for c in 0..3 {
                pixel[c] = lut.encode[((color[c] + alpha / 2) / alpha.max(1)) as usize];
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bevy::{asset::RenderAssetUsages, render::render_resource::Extent3d};

    #[test]
    fn srgb_checker_filters_in_linear_light_and_preserves_the_base() {
        let pair = [0, 0, 0, 255, 255, 255, 255, 255];
        let data = pair.repeat(64);
        let mut image = Image::new(
            Extent3d {
                width: 64,
                height: 2,
                depth_or_array_layers: 1,
            },
            TextureDimension::D2,
            data.clone(),
            TextureFormat::Rgba8UnormSrgb,
            RenderAssetUsages::default(),
        );
        generate(&mut image);
        generate(&mut image);
        assert_eq!(image.texture_descriptor.mip_level_count, 7);
        let bytes = image.data.unwrap();
        assert_eq!(&bytes[..data.len()], data);
        assert_eq!(bytes.len(), (128 + 63) * 4);
        for texel in bytes[data.len()..].chunks_exact(4) {
            assert_eq!(texel, [188, 188, 188, 255]);
        }
    }

    #[test]
    fn thin_transparent_edges_include_the_odd_final_pixel_without_bleeding() {
        let mut level = [0; 4];
        shrink(
            &[255, 0, 0, 0, 255, 0, 0, 0, 0, 128, 0, 255],
            &mut level,
            1,
            3,
            &LINEAR,
        );
        assert_eq!(level, [0, 128, 0, 85]);
        shrink(
            &[0, 0, 0, 255, 255, 255, 255, 255],
            &mut level,
            2,
            1,
            &LINEAR,
        );
        assert_eq!(level, [128, 128, 128, 255]);
    }
}
