use super::*;
#[cfg(feature = "gpu-validation")]
use bevy::render::{
    renderer::initialize_renderer,
    settings::{Backends, WgpuSettings},
};
#[cfg(feature = "gpu-validation")]
use rumoca_lab::earth::LampGrid;

fn camera() -> [f32; 25] {
    let mut view = [0.; 25];
    view[0] = 0.01;
    view[9] = 0.01;
    view[15] = 1.;
    view[17] = 300.;
    view[19] = 12.;
    view[20] = -0.15;
    view[21] = 20000.;
    view[22] = 1920.;
    view[23] = 1080.;
    view[24] = 1.;
    view
}

#[test]
fn tiled_storage_is_bounded_and_rejects_partial_records() {
    let mut view = camera();
    let size = Size::new(&[0; 20], &view).unwrap();
    assert_eq!(size.directory, 120 * 68);
    assert_eq!(size.rows, (120u32 * 68 + 81).div_ceil(WIDTH));
    assert_eq!(Size::new(&vec![0; 20 * 40_000], &view).unwrap().rows, 4096);
    assert!(Size::new(&[], &view).is_none());
    assert!(Size::new(&[0; 21], &view).is_none());
    view[22] = f32::NAN;
    assert!(Size::new(&[0; 20], &view).is_none());
}

#[cfg(feature = "gpu-validation")]
impl Probe {
    fn readback(&self) -> Vec<u32> {
        let size = self.projection.size.extent();
        let bytes = u64::from(size.width) * u64::from(size.height) * 16;
        let buffer = self.device.create_buffer(&BufferDescriptor {
            label: Some("Lamp projection readback"),
            size: bytes,
            usage: BufferUsages::MAP_READ | BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let mut encoder = self.device.create_command_encoder(&Default::default());
        encoder.copy_texture_to_buffer(
            self.texture.as_image_copy(),
            TexelCopyBufferInfo {
                buffer: &buffer,
                layout: TexelCopyBufferLayout {
                    offset: 0,
                    bytes_per_row: Some(size.width * 16),
                    rows_per_image: None,
                },
            },
            size,
        );
        self.queue.submit([encoder.finish()]);
        let slice = buffer.slice(..);
        slice.map_async(MapMode::Read, |result| result.unwrap());
        self.device.poll(PollType::wait_indefinitely()).unwrap();
        let values = slice
            .get_mapped_range()
            .unwrap()
            .chunks_exact(4)
            .map(|v| u32::from_le_bytes(v.try_into().unwrap()))
            .collect();
        buffer.unmap();
        values
    }
}

#[cfg(feature = "gpu-validation")]
fn records(data: &[u32], view: &[f32; 25]) -> Vec<[u32; 5]> {
    let directory = (view[22] as usize).div_ceil(16) * (view[23] as usize).div_ceil(16);
    let mut list = vec![];
    for tile in 0..directory {
        let mut next = data[tile * 4] as usize;
        while next != 0 {
            assert!(next >= directory && list.len() < data.len() / 4);
            let offset = next * 4;
            list.push([
                tile as u32,
                data[offset],
                data[offset + 1],
                data[offset + 2],
                data[offset + 3] >> 24,
            ]);
            next = data[offset + 3] as usize & 0xffffff;
        }
    }
    list.sort_unstable();
    list
}

// Request an adapter only for hardware validation. Headless builders still
// exercise the grid sizing, camera packing and CPU projection independently.
#[cfg(feature = "gpu-validation")]
#[test]
fn projector_matches_cpu_tiles_and_upload_on_an_available_device() {
    let settings = WgpuSettings::default();
    let adapter = bevy::tasks::block_on(initialize_renderer(
        settings.backends.unwrap_or(Backends::PRIMARY),
        None,
        &settings,
    ));
    let mut data = [[0u8; 20]; 5];
    for (i, lamp) in data.iter_mut().enumerate() {
        lamp[0..4].copy_from_slice(&(i as f32).to_le_bytes());
        lamp[12..15].copy_from_slice(&[255, 170, 60]);
        lamp[15] = (i as i8 - 1) as u8;
        lamp[18..20].copy_from_slice(&1000u16.to_le_bytes());
    }
    let mut view = camera();
    let mut probe = Probe::new(adapter.0, adapter.1, data.as_flattened(), &view).unwrap();
    let mut grid = LampGrid::default();
    assert!(grid.install(data.as_flattened()));
    for sun in [-0.15, 1., -0.15] {
        view[20] = sun;
        let reference = grid.project(&view);
        probe.project(&view).unwrap();
        let got = records(&probe.readback(), &view);
        let expected = records(reference, &view);
        if sun < 0. {
            assert!(!expected.is_empty());
        }
        assert_eq!(got.len(), expected.len());
        for (actual, reference) in got.iter().zip(&expected) {
            assert_eq!(actual[..2], reference[..2]);
            // Shader length() can contract its sum of squares into an FMA.
            assert!(actual[2].abs_diff(reference[2]) <= 3);
            assert_eq!(actual[3..], reference[3..]);
        }
        probe.upload(reference).unwrap();
        assert_eq!(&probe.readback()[..reference.len()], reference);
    }
}
