//! Device resources persist for the entire sweep. Timers exclude device
//! creation, shader compilation, host data generation and output checking.
use super::double;
use bevy::render::{
    render_resource::{binding_types::*, *},
    renderer::{RenderDevice, RenderQueue},
};
use std::{
    collections::BTreeMap,
    time::{Duration, Instant},
};

use rumoca_lab::timing::probes::{Dispatch, cases, input, validate};

const SOURCE: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/packages/lab/generated/shaders/compute-probe.wgsl"
));

const DOUBLE: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/packages/lab/generated/shaders/native/compute-probe-64.wgsl"
));
const HALF: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/packages/lab/generated/shaders/compute-matrix-16.wgsl"
));
const SINGLE: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/packages/lab/generated/shaders/compute-matrix-32.wgsl"
));
type Key = (&'static str, u32, u32);
fn key(case: &Dispatch) -> Key {
    (case.entry, case.width, case.row.precision)
}

pub(super) struct Device {
    device: RenderDevice,
    queue: RenderQueue,
    pipelines: BTreeMap<Key, ComputePipeline>,
    shape: Buffer,
    input: Buffer,
    output: Buffer,
    staging: Buffer,
    bindings: BindGroup,
}

impl Device {
    pub fn new(device: RenderDevice, queue: RenderQueue, bytes: u64) -> Option<Self> {
        let limits = device.limits();
        if limits.max_storage_buffers_per_shader_stage < 2
            || limits.max_storage_buffer_binding_size < bytes
            || limits.max_buffer_size < bytes
        {
            return None;
        }
        let threads = limits
            .max_compute_invocations_per_workgroup
            .min(limits.max_compute_workgroup_size_x);
        if threads < 64 {
            return None;
        }
        let create = |label, size, usage| {
            device.create_buffer(&BufferDescriptor {
                label: Some(label),
                size,
                usage,
                mapped_at_creation: false,
            })
        };
        let shape = create(
            "Probe shape",
            48,
            BufferUsages::UNIFORM | BufferUsages::COPY_DST,
        );
        let input = create(
            "Probe samples",
            bytes,
            BufferUsages::STORAGE | BufferUsages::COPY_DST | BufferUsages::COPY_SRC,
        );
        let output = create(
            "Probe results",
            bytes,
            BufferUsages::STORAGE | BufferUsages::COPY_SRC,
        );
        let staging = create(
            "Probe readback",
            bytes,
            BufferUsages::MAP_READ | BufferUsages::COPY_DST,
        );
        let layout = device.create_bind_group_layout(
            "Probe",
            &BindGroupLayoutEntries::sequential(
                ShaderStages::COMPUTE,
                (
                    uniform_buffer_sized(false, None),
                    storage_buffer_read_only_sized(false, None),
                    storage_buffer_sized(false, None),
                ),
            ),
        );
        let bindings = device.create_bind_group(
            "Probe",
            &layout,
            &BindGroupEntries::sequential((
                shape.as_entire_binding(),
                input.as_entire_binding(),
                output.as_entire_binding(),
            )),
        );
        let pipelines = pipelines(&device, &layout);
        Some(Self {
            device,
            queue,
            pipelines,
            shape,
            input,
            output,
            staging,
            bindings,
        })
    }

    pub fn upload(&self, data: &[u8]) -> Option<[f64; 2]> {
        let start = Instant::now();
        self.queue.write_buffer(&self.input, 0, data);
        self.finish(start, None)
    }

    pub fn configure(&self, index: usize, case: &Dispatch) -> Option<()> {
        self.pipelines.get(&key(case))?;
        if case.row.precision == 64 {
            self.queue
                .write_buffer(&self.input, 0, &double::input(case));
            let words = case.settings.map(u32::to_le_bytes);
            self.queue
                .write_buffer(&self.shape, 0, &words.as_flattened()[..16]);
            let constants = double::constants(case).map(f64::to_le_bytes);
            self.queue
                .write_buffer(&self.shape, 16, constants.as_flattened());
            return Some(());
        }
        if let Some(data) = input(index) {
            self.queue.write_buffer(&self.input, 0, &data);
        }
        self.queue.write_buffer(
            &self.shape,
            0,
            case.settings.map(u32::to_le_bytes).as_flattened(),
        );
        Some(())
    }

    pub fn run(&self, case: &Dispatch) -> Option<[f64; 2]> {
        let pipeline = self.pipelines.get(&key(case))?;
        let start = Instant::now();
        let mut encoder = self.device.create_command_encoder(&Default::default());
        {
            let mut pass = encoder.begin_compute_pass(&ComputePassDescriptor::default());
            pass.set_pipeline(pipeline);
            pass.set_bind_group(0, &*self.bindings, &[]);
            pass.dispatch_workgroups(case.x, case.y, 1);
        }
        self.finish(start, Some(encoder))
    }

    pub fn transfer(&self, data: &[u8]) -> Option<[f64; 2]> {
        self.read(&self.input, data.len() as u64, |mapped| mapped == data)
    }

    pub fn error(&self, index: usize, case: &Dispatch) -> Option<f64> {
        let mut error = None;
        if case.row.precision == 64 {
            self.read(&self.output, case.row.bytes as u64, |mapped| {
                error = double::validate(case, mapped);
                error.is_some()
            })?;
            return error;
        }
        self.read(&self.output, u64::from(case.outputs) * 4, |mapped| {
            let (words, _) = mapped.as_chunks::<4>();
            error = validate(index, words.iter().copied().map(f32::from_le_bytes));
            error.is_some()
        })?;
        error
    }

    fn read(
        &self,
        source: &Buffer,
        bytes: u64,
        validate: impl FnOnce(&[u8]) -> bool,
    ) -> Option<[f64; 2]> {
        let start = Instant::now();
        let mut encoder = self.device.create_command_encoder(&Default::default());
        encoder.copy_buffer_to_buffer(source, 0, &self.staging, 0, bytes);
        let index = self.queue.submit([encoder.finish()]);
        let slice = self.staging.slice(..bytes);
        slice.map_async(MapMode::Read, |_| {});
        let host = start.elapsed().as_secs_f64() * 1000.;
        self.device
            .poll(PollType::Wait {
                submission_index: Some(index),
                timeout: Some(Duration::from_secs(3)),
            })
            .ok()?;
        let mapped = slice.get_mapped_range().ok()?;
        let ready = start.elapsed().as_secs_f64() * 1000.;
        let ok = validate(&mapped);
        drop(mapped);
        self.staging.unmap();
        ok.then_some([host, ready])
    }

    fn finish(&self, start: Instant, encoder: Option<CommandEncoder>) -> Option<[f64; 2]> {
        let index = self.queue.submit(encoder.map(|e| e.finish()));
        let host = start.elapsed().as_secs_f64() * 1000.;
        self.device
            .poll(PollType::Wait {
                submission_index: Some(index),
                timeout: Some(Duration::from_secs(3)),
            })
            .ok()?;
        Some([host, start.elapsed().as_secs_f64() * 1000.])
    }
}

pub(super) fn supported(device: &RenderDevice, case: &Dispatch) -> bool {
    let limits = device.limits();
    let compute = case.row.threads;
    (case.row.precision != 16 || device.features().contains(WgpuFeatures::SHADER_F16))
        && (case.row.precision != 64 || device.features().contains(WgpuFeatures::SHADER_F64))
        && compute <= limits.max_compute_invocations_per_workgroup
        && case.width <= limits.max_compute_workgroup_size_x
        && (case.row.side == 0 || case.width <= limits.max_compute_workgroup_size_y)
        && case.x.max(case.y) <= limits.max_compute_workgroups_per_dimension
}

fn pipelines(device: &RenderDevice, bindings: &BindGroupLayout) -> BTreeMap<Key, ComputePipeline> {
    let shader = |source: &'static str| {
        device.create_and_validate_shader_module(ShaderModuleDescriptor {
            label: Some("Compute.Identification.Probe"),
            source: ShaderSource::Wgsl(source.into()),
        })
    };
    let compute = shader(SOURCE);
    let single = shader(SINGLE);
    let wide = device
        .features()
        .contains(WgpuFeatures::SHADER_F64)
        .then(|| shader(DOUBLE));
    let half = device
        .features()
        .contains(WgpuFeatures::SHADER_F16)
        .then(|| shader(HALF));
    let layout = device.create_pipeline_layout(&PipelineLayoutDescriptor {
        label: Some("Identification layout"),
        bind_group_layouts: &[Some(bindings)],
        immediate_size: 0,
    });
    let mut pipelines = BTreeMap::new();
    for case in cases()
        .iter()
        .chain(double::cases())
        .filter(|c| c.outputs > 0 && supported(device, c))
    {
        let module = match (case.row.side, case.row.precision) {
            (0, 64) => wide.as_ref().expect("Supported double precision"),
            (0, _) => &compute,
            (_, 16) => half.as_ref().expect("Supported half precision"),
            _ => &single,
        };
        pipelines.entry(key(case)).or_insert_with(|| {
            device.create_compute_pipeline(&RawComputePipelineDescriptor {
                label: Some(case.entry),
                layout: Some(&layout),
                entry_point: Some(case.entry),
                module,
                compilation_options: PipelineCompilationOptions {
                    constants: &[("threads", f64::from(case.width))],
                    ..Default::default()
                },
                cache: None,
            })
        });
    }
    pipelines
}
