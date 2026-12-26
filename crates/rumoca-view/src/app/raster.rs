use egui::{Context, FullOutput, Rect, TextureId, TexturesDelta, epaint::ClippedShape, pos2};
use egui_software_backend::{BufferMutRef, ColorFieldOrder, EguiSoftwareRender};
use softbuffer::Rect as Damage;
use std::num::NonZeroU32;

pub(super) struct Raster {
    painter: EguiSoftwareRender,
    previous: Vec<ClippedShape>,
    scale: f32,
    size: [u32; 2],
}

impl Raster {
    pub fn new(order: ColorFieldOrder) -> Self {
        Self {
            painter: EguiSoftwareRender::new(order).with_caching(false),
            previous: Vec::new(),
            scale: 0.,
            size: [0, 0],
        }
    }

    pub fn draw(
        &mut self,
        ctx: &Context,
        mut frame: FullOutput,
        pixels: &mut [[u8; 4]],
        size: [u32; 2],
        retained: bool,
    ) -> Option<Damage> {
        let scale = frame.pixels_per_point;
        let reuse = retained
            && self.size == size
            && self.scale == scale
            && append_only(&frame.textures_delta);
        let region = if reuse {
            changes(&self.previous, &frame.shapes)
        } else {
            Rect::EVERYTHING
        };
        self.size = size;
        self.scale = scale;
        self.previous = frame.shapes;

        let Some(area) = pixel_bounds(region, scale, size) else {
            if !frame.textures_delta.is_empty() {
                let mut buffer = BufferMutRef::new(pixels, size[0] as usize, size[1] as usize);
                self.painter
                    .render(&mut buffer, &[], &frame.textures_delta, scale);
                frame.textures_delta.clear();
            }
            return None;
        };
        let clip = Rect::from_min_max(
            pos2(area.x as f32, area.y as f32) / scale,
            pos2(
                (area.x + area.width.get()) as f32,
                (area.y + area.height.get()) as f32,
            ) / scale,
        );
        let visible: Vec<_> = self
            .previous
            .iter()
            .filter(|s| bounds(s).expand(2. / scale).intersects(clip))
            .cloned()
            .collect();
        let mut meshes = ctx.tessellate(visible, scale);
        for job in &mut meshes {
            job.clip_rect = job.clip_rect.intersect(clip);
        }
        let mut buffer = BufferMutRef::new(pixels, size[0] as usize, size[1] as usize);
        self.painter
            .render(&mut buffer, &meshes, &frame.textures_delta, scale);
        frame.textures_delta.clear();
        Some(area)
    }
}

fn append_only(textures: &TexturesDelta) -> bool {
    // Partial updates of egui's font atlas append glyphs. Repacking replaces the whole atlas.
    textures.free.is_empty()
        && textures.set.iter().all(|(id, updates)| {
            *id == TextureId::default() && updates.iter().all(|update| !update.is_whole())
        })
}

fn bounds(shape: &ClippedShape) -> Rect {
    let rect = shape.transform_after_tessellation * shape.shape.visual_bounding_rect();
    shape.clip_rect.intersect(rect)
}

fn changes(before: &[ClippedShape], after: &[ClippedShape]) -> Rect {
    // Include both footprints so moving and removing controls restores what was underneath.
    let mut area = Rect::NOTHING;
    for (old, new) in before.iter().zip(after) {
        if old != new {
            area |= bounds(old);
            area |= bounds(new);
        }
    }
    for shape in before
        .iter()
        .skip(after.len())
        .chain(after.iter().skip(before.len()))
    {
        area |= bounds(shape);
    }
    area
}

fn pixel_bounds(area: Rect, scale: f32, [w, h]: [u32; 2]) -> Option<Damage> {
    let x = ((area.left() * scale - 2.).floor() as u32).min(w);
    let y = ((area.top() * scale - 2.).floor() as u32).min(h);
    let right = ((area.right() * scale + 2.).ceil() as u32).min(w);
    let bottom = ((area.bottom() * scale + 2.).ceil() as u32).min(h);
    Some(Damage {
        x,
        y,
        width: NonZeroU32::new(right.checked_sub(x)?)?,
        height: NonZeroU32::new(bottom.checked_sub(y)?)?,
    })
}
