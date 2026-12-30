//! Reuse the Lab mark and Modelica tab strokes across menu and dock rebuilds.
use bevy::{
    asset::RenderAssetUsages,
    prelude::*,
    render::render_resource::{Extent3d, TextureDimension, TextureFormat},
};
use rumoca_lab::{
    actions::{Id, Palette},
    appearance::{LAB_ICON_SIZE, lab_icon},
};
use std::collections::{BTreeMap, btree_map::Entry};
use zeno::{Cap, Join, Mask, Stroke};

const SIZE: u32 = 48;

#[derive(Default)]
pub(crate) struct TabIcons {
    strokes: BTreeMap<Id, Handle<Image>>,
    marks: [Option<Handle<Image>>; 2],
}

impl TabIcons {
    pub(crate) fn mark(&mut self, images: &mut Assets<Image>, palette: &Palette) -> ImageNode {
        let daylight = palette.value == "daylight";
        let handle = self.marks[usize::from(daylight)]
            .get_or_insert_with(|| images.add(square(LAB_ICON_SIZE, lab_icon(daylight))));
        ImageNode::new(handle.clone())
    }

    pub(crate) fn image(
        &mut self,
        id: Id,
        images: &mut Assets<Image>,
        color: Color,
    ) -> Option<ImageNode> {
        let handle = match self.strokes.entry(id) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) => entry.insert(images.add(raster(id)?)),
        };
        Some(ImageNode::new(handle.clone()).with_color(color))
    }
}

fn raster(id: Id) -> Option<Image> {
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
    let rgba = alpha.into_iter().flat_map(|a| [255, 255, 255, a]).collect();
    Some(square(SIZE, rgba))
}

fn square(size: u32, rgba: Vec<u8>) -> Image {
    Image::new(
        Extent3d {
            width: size,
            height: size,
            depth_or_array_layers: 1,
        },
        TextureDimension::D2,
        rgba,
        TextureFormat::Rgba8UnormSrgb,
        RenderAssetUsages::default(),
    )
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
        assert!(icons.image(Id::Pause, &mut images, Color::WHITE).is_none());
        assert_eq!(images.len(), Id::Root.children().len());
    }

    #[test]
    fn launcher_and_dock_reuse_two_untinted_lab_marks() {
        let mut images = Assets::default();
        let mut icons = TabIcons::default();
        let palette = |name| {
            rumoca_lab::actions::PALETTES
                .iter()
                .find(|p| p.value == name)
                .unwrap()
        };
        let ocean = icons.mark(&mut images, palette("ocean"));
        let daylight = icons.mark(&mut images, palette("daylight"));
        let contrast = icons.mark(&mut images, palette("contrast"));
        assert_eq!(ocean.image, contrast.image);
        assert_ne!(ocean.image, daylight.image);
        assert_eq!(images.len(), 2);
        for (mark, light) in [(ocean, false), (daylight, true)] {
            assert_eq!(mark.color, Color::WHITE);
            let image = images.get(&mark.image).unwrap();
            assert_eq!(
                (image.width(), image.height()),
                (LAB_ICON_SIZE, LAB_ICON_SIZE)
            );
            assert_eq!(image.data.as_deref(), Some(lab_icon(light).as_slice()));
        }
    }
}
