//! Vertex formats and bindings for the shared Lab display shader.
use super::{FORMAT, RenderDevice, SRGB};
use bevy::{prelude::default, render::render_resource::*};

pub(super) const MARK_BYTES: usize = 40;

pub(super) struct Pipelines {
    pub marks: RenderPipeline,
    pub chart: RenderPipeline,
    pub video: RenderPipeline,
    pub resolve: RenderPipeline,
    pub resample: RenderPipeline,
    pub mip: RenderPipeline,
    pub sampler: Sampler,
}

fn instance(
    array_stride: u64,
    attributes: &[VertexAttribute],
) -> Option<RawVertexBufferLayout<'_>> {
    Some(RawVertexBufferLayout {
        array_stride,
        step_mode: VertexStepMode::Instance,
        attributes,
    })
}

fn attribute(shader_location: u32, format: VertexFormat, offset: u64) -> VertexAttribute {
    VertexAttribute {
        format,
        offset,
        shader_location,
    }
}

impl Pipelines {
    pub fn new(device: &RenderDevice) -> Self {
        let module = device.create_and_validate_shader_module(ShaderModuleDescriptor {
            label: Some("Cockpit display"),
            source: ShaderSource::Wgsl(rumoca_lab::deck::DISPLAY_WGSL.into()),
        });
        let stage =
            |vertex, fragment, buffers: &[Option<RawVertexBufferLayout<'_>>], blend, format| {
                device.create_render_pipeline(&RawRenderPipelineDescriptor {
                    label: Some(fragment),
                    layout: None,
                    vertex: RawVertexState {
                        module: &module,
                        entry_point: Some(vertex),
                        compilation_options: default(),
                        buffers,
                    },
                    primitive: PrimitiveState {
                        topology: PrimitiveTopology::TriangleStrip,
                        ..default()
                    },
                    depth_stencil: None,
                    multisample: default(),
                    fragment: Some(RawFragmentState {
                        module: &module,
                        entry_point: Some(fragment),
                        compilation_options: default(),
                        targets: &[Some(ColorTargetState {
                            format,
                            blend,
                            write_mask: ColorWrites::ALL,
                        })],
                    }),
                    multiview_mask: None,
                    cache: None,
                })
            };
        let attributes = [
            attribute(0, VertexFormat::Float32x4, 0),
            attribute(1, VertexFormat::Float32x4, 16),
            attribute(2, VertexFormat::Float32, 32),
            attribute(3, VertexFormat::Unorm8x4, 36),
        ];
        let marks = [instance(MARK_BYTES as u64, &attributes)];
        let rect = [instance(16, &attributes[..1])];
        let blend = Some(BlendState::ALPHA_BLENDING);
        Self {
            marks: stage("mark", "coverage", &marks, blend, FORMAT),
            chart: stage("tile", "survey", &rect, blend, FORMAT),
            video: stage("sheet", "lens", &[], blend, FORMAT),
            resolve: stage("sheet", "resolve", &[], None, FORMAT),
            resample: stage("sheet", "resample", &[], None, FORMAT),
            mip: stage("sheet", "filter_mip", &[], None, SRGB),
            sampler: device.create_sampler(&SamplerDescriptor {
                mag_filter: FilterMode::Linear,
                min_filter: FilterMode::Linear,
                ..default()
            }),
        }
    }
}
