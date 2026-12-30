//! Reuse the Modelica tab strokes across dock rebuilds and palette changes.
use bevy::{
    asset::RenderAssetUsages,
    image::{CompressedImageFormats, ImageSampler, ImageType},
    prelude::*,
    render::render_resource::{Extent3d, TextureDimension, TextureFormat},
};
use rumoca_lab::actions::Id;
use std::collections::{BTreeMap, btree_map::Entry};
use zeno::{Cap, Join, Mask, Stroke};

const SIZE: u32 = 48;

#[derive(Default)]
pub(crate) struct TabIcons(BTreeMap<Id, Handle<Image>>);

impl TabIcons {
    pub(crate) fn image(
        &mut self,
        id: Id,
        images: &mut Assets<Image>,
        color: Color,
    ) -> Option<ImageNode> {
        let handle = match self.0.entry(id) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) => entry.insert(images.add(raster(id)?)),
        };
        let tint = if id == Id::DockToggle {
            Color::WHITE
        } else {
            color
        };
        Some(ImageNode::new(handle.clone()).with_color(tint))
    }
}

fn raster(id: Id) -> Option<Image> {
    if id == Id::DockToggle {
        return Image::from_buffer(
            include_bytes!("../../../../../../assets/brand/rumoca.png"),
            ImageType::Extension("png"),
            CompressedImageFormats::NONE,
            true,
            ImageSampler::default(),
            RenderAssetUsages::default(),
        )
        .ok();
    }
    if matches!(id, Id::Root | Id::Header) {
        return None;
    }
    let path = id.widget().icon_path;
    if path.is_empty() {
        return None;
    }
    let scale = SIZE as f32 / 24.;
    let (alpha, _) = Mask::new(path)
        .size(SIZE, SIZE)
        .transform(Some(zeno::Transform::scale(scale, scale)))
        .style(Stroke::new(1.8).join(Join::Round).cap(Cap::Round))
        .render();
    Some(Image::new(
        Extent3d {
            width: SIZE,
            height: SIZE,
            depth_or_array_layers: 1,
        },
        TextureDimension::D2,
        alpha.into_iter().flat_map(|a| [255, 255, 255, a]).collect(),
        TextureFormat::Rgba8UnormSrgb,
        RenderAssetUsages::default(),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dock_tabs_reuse_their_strokes_when_recolored() {
        let mut images = Assets::default();
        let mut icons = TabIcons::default();
        for id in Id::Root.children() {
            zeno::validate_svg(id.widget().icon_path).unwrap();
            let light = icons.image(id, &mut images, Color::WHITE).unwrap();
            let dark = icons.image(id, &mut images, Color::BLACK).unwrap();
            assert_eq!(light.image, dark.image);
            assert_eq!(dark.color, Color::BLACK);
            let image = images.get(&dark.image).unwrap();
            assert_eq!((image.width(), image.height()), (SIZE, SIZE));
            let pixels = image.data.as_ref().unwrap().chunks_exact(4);
            assert!(pixels.clone().any(|p| p[3] == 255), "{id:?}");
            assert!(pixels.clone().any(|p| p[3] == 0), "{id:?}");
        }
        let logo = icons
            .image(Id::DockToggle, &mut images, Color::BLACK)
            .unwrap();
        assert_eq!(logo.color, Color::WHITE);
        assert!(icons.image(Id::Pause, &mut images, Color::WHITE).is_none());
        assert_eq!(images.len(), Id::Root.children().len() + 1);
    }
}
