//! One reusable set of GPU resources per live surface. A frame submits one
//! command buffer containing every due display and its filtered mip chain.
use super::{
    Background, Commands, FORMAT, LEVELS, Picture, SRGB,
    pipeline::{MARK_BYTES, Pipelines},
};
use bevy::{
    prelude::{LinearRgba, default},
    render::{
        render_asset::RenderAssets,
        render_resource::*,
        renderer::{RenderDevice, RenderQueue},
        texture::GpuImage,
    },
};
use std::collections::BTreeMap;

pub(super) struct Pass<'a> {
    device: &'a RenderDevice,
    queue: &'a RenderQueue,
    images: &'a RenderAssets<GpuImage>,
    pipelines: &'a Pipelines,
    encoder: CommandEncoder,
}

impl<'a> Pass<'a> {
    pub fn new(
        device: &'a RenderDevice,
        queue: &'a RenderQueue,
        images: &'a RenderAssets<GpuImage>,
        pipelines: &'a Pipelines,
    ) -> Self {
        let encoder = device.create_command_encoder(&CommandEncoderDescriptor {
            label: Some("Cockpit displays"),
        });
        Self {
            device,
            queue,
            images,
            pipelines,
            encoder,
        }
    }

    pub fn submit(self) {
        self.queue.submit([self.encoder.finish()]);
    }

    fn buffer(&self, size: u64, purpose: BufferUsages) -> Buffer {
        self.device.create_buffer(&BufferDescriptor {
            label: Some("Display commands"),
            size,
            usage: BufferUsages::COPY_DST | purpose,
            mapped_at_creation: false,
        })
    }

    fn bind(&self, pipeline: &RenderPipeline, entries: &[BindGroupEntry]) -> BindGroup {
        self.device.create_bind_group(
            "Display",
            &pipeline.get_bind_group_layout(0).into(),
            entries,
        )
    }

    fn photo(&mut self, image: &GpuImage) -> TextureView {
        let desc = &image.texture_descriptor;
        if desc.format == FORMAT || desc.view_formats.contains(&FORMAT) {
            return level(&image.texture, 0, FORMAT);
        }
        // The navigation UI also owns this sRGB image. If it has no raw view,
        // reinterpret the colour bytes once on the GPU without changing its sampler.
        if desc.format != TextureFormat::Rgba8UnormSrgb
            || !desc.usage.contains(TextureUsages::COPY_SRC)
        {
            return image.texture_view.clone();
        }
        let raw = self.device.create_texture(&TextureDescriptor {
            label: Some("Display survey"),
            size: desc.size,
            mip_level_count: 1,
            sample_count: 1,
            dimension: TextureDimension::D2,
            format: FORMAT,
            usage: TextureUsages::COPY_DST | TextureUsages::TEXTURE_BINDING,
            view_formats: &[],
        });
        self.encoder.copy_texture_to_texture(
            image.texture.as_image_copy(),
            raw.as_image_copy(),
            desc.size,
        );
        level(&raw, 0, FORMAT)
    }
}

fn level(texture: &Texture, base_mip_level: u32, format: TextureFormat) -> TextureView {
    texture.create_view(&TextureViewDescriptor {
        format: Some(format),
        base_mip_level,
        mip_level_count: Some(1),
        ..default()
    })
}

fn attachment(view: &TextureView, [r, g, b, a]: [f32; 4]) -> RenderPassColorAttachment<'_> {
    RenderPassColorAttachment {
        view,
        resolve_target: None,
        depth_slice: None,
        ops: Operations {
            load: LoadOp::Clear(LinearRgba::new(r, g, b, a).into()),
            store: StoreOp::Store,
        },
    }
}

struct Source {
    id: TextureId,
    video: bool,
    group: BindGroup,
}

pub(super) struct Sheet {
    base: TextureView,
    output: [TextureView; LEVELS],
    filters: [BindGroup; LEVELS],
    resample: BindGroup,
    uniform: Buffer,
    marks: BindGroup,
    vertices: Buffer,
    inputs: BTreeMap<Picture, Source>,
}

impl Sheet {
    pub fn new(pass: &Pass, texture: &Texture) -> Self {
        let base = pass
            .device
            .create_texture(&TextureDescriptor {
                label: Some("Display ink"),
                size: texture.size(),
                mip_level_count: 1,
                sample_count: 1,
                dimension: TextureDimension::D2,
                format: FORMAT,
                usage: TextureUsages::RENDER_ATTACHMENT | TextureUsages::TEXTURE_BINDING,
                view_formats: &[],
            })
            .create_view(&default());
        let uniform = pass.buffer(48, BufferUsages::UNIFORM);
        let marks = pass.bind(
            &pass.pipelines.marks,
            &BindGroupEntries::single(uniform.as_entire_binding()),
        );
        // The list stores sRGB bytes, but alpha-weighted filtering must average
        // linear-light values. Both reads and writes use sRGB views for mipmaps.
        let output =
            std::array::from_fn(|i| level(texture, i as u32, if i == 0 { FORMAT } else { SRGB }));
        let first = level(texture, 0, SRGB);
        let filters = std::array::from_fn(|i| {
            let (pipeline, source) = if i == 0 {
                (&pass.pipelines.resolve, &base)
            } else if i == 1 {
                (&pass.pipelines.mip, &first)
            } else {
                (&pass.pipelines.mip, &output[i - 1])
            };
            pass.bind(
                pipeline,
                &[BindGroupEntry {
                    binding: 1,
                    resource: BindingResource::TextureView(source),
                }],
            )
        });
        let resample = pass.bind(
            &pass.pipelines.resample,
            &[
                BindGroupEntry {
                    binding: 1,
                    resource: BindingResource::TextureView(&base),
                },
                BindGroupEntry {
                    binding: 2,
                    resource: BindingResource::Sampler(&pass.pipelines.sampler),
                },
            ],
        );
        Self {
            base,
            output,
            filters,
            resample,
            uniform,
            marks,
            vertices: pass.buffer(256, BufferUsages::VERTEX),
            inputs: BTreeMap::new(),
        }
    }

    fn sources(&mut self, pass: &mut Pass, layer: &Background) {
        self.inputs.retain(|id, source| {
            pass.images
                .get(*id)
                .is_some_and(|image| image.texture.id() == source.id)
                && source.video == layer.video.is_some()
                && (layer.video == Some(*id) || layer.tiles.iter().any(|tile| tile.0 == *id))
        });
        let pipeline = if layer.video.is_some() {
            &pass.pipelines.video
        } else {
            &pass.pipelines.chart
        };
        for id in layer
            .video
            .into_iter()
            .chain(layer.tiles.iter().map(|tile| tile.0))
        {
            let Some(image) = pass.images.get(id) else {
                continue;
            };
            if self.inputs.contains_key(&id) {
                continue;
            }
            let raw = pass.photo(image);
            let group = pass.bind(
                pipeline,
                &BindGroupEntries::sequential((
                    self.uniform.as_entire_binding(),
                    &raw,
                    &pass.pipelines.sampler,
                )),
            );
            self.inputs.insert(
                id,
                Source {
                    id: image.texture.id(),
                    video: layer.video.is_some(),
                    group,
                },
            );
        }
    }

    fn upload(&mut self, pass: &Pass, list: &Commands) {
        let [c, s] = list.background.turn;
        let [gain, contrast] = list.background.levels;
        let [r, g, b, a] = list.background.shade;
        let size = self.base.texture().size();
        let uniform = [
            size.width as f32,
            size.height as f32,
            c,
            s,
            gain,
            contrast,
            0.,
            0.,
            r,
            g,
            b,
            a,
        ];
        pass.queue.write_buffer(
            &self.uniform,
            0,
            uniform.map(f32::to_le_bytes).as_flattened(),
        );
        let marks = list.marks.len() as u64;
        let needed = marks + 16 * list.background.tiles.len() as u64;
        if needed > self.vertices.size() {
            self.vertices = pass.buffer(needed.next_power_of_two(), BufferUsages::VERTEX);
        }
        if marks > 0 {
            pass.queue.write_buffer(&self.vertices, 0, &list.marks);
        }
        for (i, (_, rect)) in list.background.tiles.iter().enumerate() {
            pass.queue.write_buffer(
                &self.vertices,
                marks + 16 * i as u64,
                rect.map(f32::to_le_bytes).as_flattened(),
            );
        }
    }

    pub fn draw(&mut self, pass: &mut Pass, list: &Commands) -> bool {
        self.sources(pass, &list.background);
        self.upload(pass, list);
        let layer = &list.background;
        let pipes = pass.pipelines;
        let mut paint = pass.encoder.begin_render_pass(&RenderPassDescriptor {
            label: Some("Display layers"),
            color_attachments: &[Some(attachment(&self.base, layer.clear))],
            ..default()
        });
        if let Some(video) = layer.video.and_then(|id| self.inputs.get(&id)) {
            paint.set_pipeline(&pipes.video);
            paint.set_bind_group(0, &*video.group, &[]);
            paint.draw(0..4, 0..1);
        }
        if !layer.tiles.is_empty() {
            paint.set_pipeline(&pipes.chart);
            paint.set_vertex_buffer(0, *self.vertices.slice(list.marks.len() as u64..));
            for (i, (id, _)) in layer.tiles.iter().enumerate() {
                if let Some(tile) = self.inputs.get(id) {
                    paint.set_bind_group(0, &*tile.group, &[]);
                    paint.draw(0..4, i as u32..i as u32 + 1);
                }
            }
        }
        if !list.marks.is_empty() {
            paint.set_pipeline(&pipes.marks);
            paint.set_bind_group(0, &*self.marks, &[]);
            paint.set_vertex_buffer(0, *self.vertices.slice(..));
            paint.draw(0..4, 0..(list.marks.len() / MARK_BYTES) as u32);
        }
        drop(paint);
        for (i, (view, filter)) in self.output.iter().zip(&self.filters).enumerate() {
            let pipeline = if i == 0 { &pipes.resolve } else { &pipes.mip };
            blit(&mut pass.encoder, view, pipeline, filter);
        }
        let Some((array, index)) = list.ray else {
            return true;
        };
        let Some(image) = pass.images.get(array) else {
            return false;
        };
        let view = image.texture.create_view(&TextureViewDescriptor {
            format: Some(FORMAT),
            dimension: Some(TextureViewDimension::D2),
            base_array_layer: index,
            array_layer_count: Some(1),
            ..default()
        });
        blit(&mut pass.encoder, &view, &pipes.resample, &self.resample);
        true
    }
}

fn blit(
    encoder: &mut CommandEncoder,
    view: &TextureView,
    pipeline: &RenderPipeline,
    group: &BindGroup,
) {
    let mut blit = encoder.begin_render_pass(&RenderPassDescriptor {
        label: Some("Display resolve"),
        color_attachments: &[Some(attachment(view, [0.; 4]))],
        ..default()
    });
    blit.set_pipeline(pipeline);
    blit.set_bind_group(0, &**group, &[]);
    blit.draw(0..4, 0..1);
}
