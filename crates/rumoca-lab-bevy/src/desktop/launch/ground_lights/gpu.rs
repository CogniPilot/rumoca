//! Validate the lighting estimate against two independent compute dispatches.
use bevy::render::{
    render_resource::{binding_types::*, *},
    renderer::{RenderDevice, RenderQueue},
};
use rumoca_lab::earth::LAMP_GRID_WIDTH;
use std::time::{Duration, Instant};

const WIDTH: u32 = LAMP_GRID_WIDTH as u32;
const FORMAT: TextureFormat = TextureFormat::Rgba32Uint;
const BINDINGS: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/packages/lab/generated/shaders/LampBindings.wgsl"
));

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Size {
    pub rows: u32,
    count: u32,
    directory: u32,
}

impl Size {
    pub fn new(data: &[u8], view: &[f32; 25]) -> Option<Self> {
        let [w, h] = [view[22], view[23]];
        if data.is_empty()
            || !data.len().is_multiple_of(20)
            || !(1. ..=16000.).contains(&w)
            || !(1. ..=16000.).contains(&h)
        {
            return None;
        }
        let directory = (w as u32).div_ceil(16) * (h as u32).div_ceil(16);
        let count = u32::try_from(data.len() / 20).ok()?;
        // A 63.75-pixel radius can overlap at most nine tiles per axis.
        let rows = directory
            .saturating_add(count.saturating_mul(81))
            .div_ceil(WIDTH)
            .min(4096);
        Some(Self {
            rows,
            count,
            directory,
        })
    }

    pub fn supported(self, device: &RenderDevice) -> bool {
        let limits = device.limits();
        limits.max_storage_buffers_per_shader_stage >= 2
            && limits.max_storage_textures_per_shader_stage >= 1
            && limits.max_compute_invocations_per_workgroup >= 64
            && limits.max_compute_workgroup_size_x >= 64
            && limits.max_compute_workgroups_per_dimension
                >= self.count.max(self.directory).div_ceil(64)
            && limits.max_texture_dimension_2d >= WIDTH.max(self.rows)
            && limits.max_storage_buffer_binding_size >= u64::from(self.count) * 20
    }

    pub fn extent(self) -> Extent3d {
        Extent3d {
            width: WIDTH,
            height: self.rows,
            depth_or_array_layers: 1,
        }
    }
}

struct Kernels {
    project: ComputePipeline,
    publish: ComputePipeline,
    bindings: BindGroupLayout,
}

impl Kernels {
    fn new(device: &RenderDevice) -> Self {
        let module = device.create_and_validate_shader_module(ShaderModuleDescriptor {
            label: Some("LampProfile"),
            source: ShaderSource::Wgsl(BINDINGS.into()),
        });
        let bindings = device.create_bind_group_layout(
            "Lamp survey",
            &BindGroupLayoutEntries::sequential(
                ShaderStages::COMPUTE,
                (
                    uniform_buffer_sized(false, None),
                    storage_buffer_read_only_sized(false, None),
                    storage_buffer_sized(false, None),
                    texture_storage_2d(FORMAT, StorageTextureAccess::WriteOnly),
                ),
            ),
        );
        let layout = device.create_pipeline_layout(&PipelineLayoutDescriptor {
            label: Some("Project ground lights"),
            bind_group_layouts: &[Some(&bindings)],
            immediate_size: 0,
        });
        let stage = |entry| {
            device.create_compute_pipeline(&RawComputePipelineDescriptor {
                layout: Some(&layout),
                label: Some(entry),
                module: &module,
                entry_point: Some(entry),
                compilation_options: Default::default(),
                cache: None,
            })
        };
        Self {
            project: stage("project_survey"),
            publish: stage("publish_survey"),
            bindings,
        }
    }
}

struct Projection {
    kernels: Kernels,
    size: Size,
    camera: Buffer,
    heads: Buffer,
    group: BindGroup,
}

impl Projection {
    pub fn new(device: &RenderDevice, data: &[u8], size: Size, output: &TextureView) -> Self {
        let kernels = Kernels::new(device);
        let camera = device.create_buffer(&BufferDescriptor {
            label: Some("Lamp camera"),
            size: 112,
            usage: BufferUsages::UNIFORM | BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let heads = device.create_buffer(&BufferDescriptor {
            label: Some("Lamp tile heads"),
            size: u64::from(size.directory + 1) * 4,
            usage: BufferUsages::STORAGE | BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let records = device.create_buffer_with_data(&BufferInitDescriptor {
            label: Some("Ground light survey"),
            contents: data,
            usage: BufferUsages::STORAGE,
        });
        let group = device.create_bind_group(
            "Lamp projection",
            &kernels.bindings,
            &BindGroupEntries::sequential((
                camera.as_entire_binding(),
                records.as_entire_binding(),
                heads.as_entire_binding(),
                output,
            )),
        );
        Self {
            kernels,
            size,
            camera,
            heads,
            group,
        }
    }

    pub fn encode(&self, queue: &RenderQueue, encoder: &mut CommandEncoder, view: &[f32; 25]) {
        let mut bytes = [0; 112];
        for (dst, value) in bytes.chunks_exact_mut(4).zip(view) {
            dst.copy_from_slice(&value.to_le_bytes());
        }
        queue.write_buffer(&self.camera, 0, &bytes);
        encoder.clear_buffer(&self.heads, 0, None);
        let mut pass = encoder.begin_compute_pass(&ComputePassDescriptor {
            label: Some("Ground light tiles"),
            ..Default::default()
        });
        pass.set_pipeline(&self.kernels.project);
        pass.set_bind_group(0, &*self.group, &[]);
        pass.dispatch_workgroups(self.size.count.div_ceil(64), 1, 1);
        pass.set_pipeline(&self.kernels.publish);
        pass.dispatch_workgroups(self.size.directory.div_ceil(64), 1, 1);
    }
}

pub(super) fn pixels(texels: &[u32]) -> Vec<u8> {
    texels
        .iter()
        .map(|v| v.to_le_bytes())
        .collect::<Vec<_>>()
        .into_flattened()
}

pub(crate) struct Probe {
    device: RenderDevice,
    queue: RenderQueue,
    projection: Projection,
    texture: Texture,
}

impl Probe {
    pub(crate) fn new(
        device: RenderDevice,
        queue: RenderQueue,
        data: &[u8],
        view: &[f32; 25],
    ) -> Option<Self> {
        let size = Size::new(data, view).filter(|s| s.supported(&device))?;
        let texture = device.create_texture(&TextureDescriptor {
            label: Some("Ground light calibration"),
            size: size.extent(),
            mip_level_count: 1,
            sample_count: 1,
            dimension: TextureDimension::D2,
            format: FORMAT,
            view_formats: &[],
            usage: TextureUsages::TEXTURE_BINDING
                | TextureUsages::STORAGE_BINDING
                | TextureUsages::COPY_DST
                | TextureUsages::COPY_SRC,
        });
        let projection = Projection::new(
            &device,
            data,
            size,
            &texture.create_view(&Default::default()),
        );
        Some(Self {
            device,
            queue,
            projection,
            texture,
        })
    }

    pub(crate) fn project(&mut self, view: &[f32; 25]) -> Option<[f64; 2]> {
        let now = Instant::now();
        let mut encoder = self.device.create_command_encoder(&Default::default());
        self.projection.encode(&self.queue, &mut encoder, view);
        self.measure(now, Some(encoder))
    }

    pub(crate) fn upload(&mut self, texels: &[u32]) -> Option<[f64; 2]> {
        let now = Instant::now();
        let rows = texels.len() / (LAMP_GRID_WIDTH * 4);
        if rows == 0
            || !texels.len().is_multiple_of(LAMP_GRID_WIDTH * 4)
            || rows > self.texture.height() as usize
        {
            return None;
        }
        self.queue.write_texture(
            self.texture.as_image_copy(),
            &pixels(texels),
            TexelCopyBufferLayout {
                offset: 0,
                bytes_per_row: Some(WIDTH * 16),
                rows_per_image: None,
            },
            Extent3d {
                width: WIDTH,
                height: rows as u32,
                depth_or_array_layers: 1,
            },
        );
        self.measure(now, None)
    }

    fn measure(&self, now: Instant, encoder: Option<CommandEncoder>) -> Option<[f64; 2]> {
        let index = self.queue.submit(encoder.map(|e| e.finish()));
        let host = now.elapsed().as_secs_f64() * 1000.;
        self.device
            .poll(PollType::Wait {
                submission_index: Some(index),
                timeout: Some(Duration::from_secs(5)),
            })
            .ok()?;
        Some([host, now.elapsed().as_secs_f64() * 1000.])
    }
}

#[cfg(test)]
mod tests;
