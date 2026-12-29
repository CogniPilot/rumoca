use super::*;

#[test]
fn targets_keep_their_pixels_on_the_gpu() {
    for surface in rumoca_lab::deck::SURFACES {
        let image = blank(surface.size());
        assert!(image.data.is_none());
        assert!(
            image
                .texture_descriptor
                .usage
                .contains(TextureUsages::RENDER_ATTACHMENT)
        );
        assert_eq!(image.texture_descriptor.mip_level_count, LEVELS as u32);
        assert_eq!(image.texture_descriptor.view_formats, &[FORMAT]);
    }
}

#[cfg(feature = "gpu-validation")]
fn sample(
    device: &RenderDevice,
    queue: &RenderQueue,
    texture: &Texture,
    x: u32,
    level: u32,
    layer: u32,
) -> [u8; 4] {
    let pixels = device.create_buffer(&BufferDescriptor {
        label: Some("Test display probe"),
        size: 4,
        usage: BufferUsages::COPY_DST | BufferUsages::MAP_READ,
        mapped_at_creation: false,
    });
    let mut encoder = device.create_command_encoder(&default());
    let mut src = texture.as_image_copy();
    src.origin.x = x;
    src.origin.z = layer;
    src.mip_level = level;
    encoder.copy_texture_to_buffer(
        src,
        TexelCopyBufferInfo {
            buffer: &pixels,
            layout: default(),
        },
        Extent3d {
            width: 1,
            height: 1,
            depth_or_array_layers: 1,
        },
    );
    let index = queue.submit([encoder.finish()]);
    let slice = pixels.slice(..);
    slice.map_async(MapMode::Read, |_| {});
    device
        .poll(PollType::Wait {
            submission_index: Some(index),
            timeout: Some(std::time::Duration::from_secs(10)),
        })
        .unwrap();
    let rgba = slice.get_mapped_range().unwrap();
    rgba[..].try_into().unwrap()
}

#[cfg(feature = "gpu-validation")]
fn gray(device: &RenderDevice, queue: &RenderQueue, alias: bool) -> GpuImage {
    let mut descriptor = target([1; 2]).texture_descriptor;
    descriptor.usage |= TextureUsages::COPY_DST | TextureUsages::COPY_SRC;
    if !alias {
        descriptor.view_formats = &[];
    }
    let texture = device.create_texture(&descriptor);
    queue.write_texture(
        texture.as_image_copy(),
        &[128, 128, 128, 255],
        default(),
        descriptor.size,
    );
    GpuImage {
        texture_view: texture.create_view(&default()),
        texture,
        sampler: device.create_sampler(&default()),
        texture_descriptor: descriptor,
        texture_view_descriptor: None,
        had_data: false,
    }
}

#[cfg(feature = "gpu-validation")]
fn ray_array(device: &RenderDevice) -> GpuImage {
    let mut descriptor = target([2; 2]).texture_descriptor;
    descriptor.size.depth_or_array_layers = 2;
    descriptor.usage |= TextureUsages::COPY_SRC;
    let texture = device.create_texture(&descriptor);
    GpuImage {
        texture_view: texture.create_view(&default()),
        texture,
        sampler: device.create_sampler(&default()),
        texture_descriptor: descriptor,
        texture_view_descriptor: None,
        had_data: false,
    }
}

// Texture filtering and sRGB conversion can round on either side of an octet.
#[cfg(feature = "gpu-validation")]
fn filtered(actual: [u8; 4], expected: [u8; 4]) {
    assert!(
        actual
            .iter()
            .zip(expected)
            .all(|(&a, b)| a.abs_diff(b) <= 1),
        "{actual:?} vs {expected:?}"
    );
}

#[cfg(feature = "gpu-validation")]
#[test]
fn gpu_preserves_strokes_camera_and_raw_survey_colours() {
    use bevy::render::{
        renderer::initialize_renderer,
        settings::{Backends, WgpuSettings},
    };
    let settings = WgpuSettings::default();
    let renderer = bevy::tasks::block_on(initialize_renderer(
        settings.backends.unwrap_or(Backends::PRIMARY),
        None,
        &settings,
    ));
    let (device, queue) = (renderer.0, renderer.1);
    let mut target = blank([4; 2]);
    target.texture_descriptor.usage |= TextureUsages::COPY_SRC;
    let output = device.create_texture(&target.texture_descriptor);
    let mut images = RenderAssets::<GpuImage>::default();
    let id = Handle::<Image>::default().id();
    images.insert(id, gray(&device, &queue, true));
    let pipes = pipeline::Pipelines::new(&device);
    let mut sheet = gpu::Sheet::new(&gpu::Pass::new(&device, &queue, &images, &pipes), &output);
    let mut canvas = rumoca_lab::deck::Image::display_list([4; 2]);
    canvas.rect(0, 0, 1, 1, [124, 255, 158, 255]);
    assert!(canvas.rgba.is_empty());
    assert_eq!(canvas.display_data().len(), pipeline::MARK_BYTES);
    let mut commands = Commands {
        marks: canvas.display_data().to_vec(),
        ..default()
    };
    let render = |sheet: &mut gpu::Sheet, commands: &Commands, images: &RenderAssets<GpuImage>| {
        let mut pass = gpu::Pass::new(&device, &queue, images, &pipes);
        sheet.draw(&mut pass, commands);
        pass.submit();
    };
    render(&mut sheet, &commands, &images);
    let read = |x, level| sample(&device, &queue, &output, x, level, 0);
    assert_eq!(read(0, 0), [124, 255, 158, 255]);
    filtered(read(0, 1), [124, 255, 158, 64]);
    filtered(read(0, 2), [124, 255, 158, 16]);
    let ray: Handle<Image> = bevy::asset::uuid_handle!("576b9294-f34d-4466-8fcb-242f86e09d6a");
    let array = ray_array(&device);
    let layers = array.texture.clone();
    images.insert(ray.id(), array);
    commands.ray = Some((ray.id(), 1));
    render(&mut sheet, &commands, &images);
    filtered(
        sample(&device, &queue, &layers, 0, 0, 1),
        [124, 255, 158, 64],
    );
    assert_eq!(sample(&device, &queue, &layers, 0, 0, 0), [0; 4]);
    commands.background.video = Some(id);
    commands.background.levels = [1.; 2];
    render(&mut sheet, &commands, &images);
    assert_eq!(read(0, 0), [124, 255, 158, 255]);
    filtered(read(1, 0), [38, 109, 63, 255]);
    filtered(
        sample(&device, &queue, &layers, 1, 0, 1),
        [38, 109, 63, 255],
    );
    images.insert(id, gray(&device, &queue, false));
    commands.background = Background {
        turn: [1., 0.],
        tiles: vec![(id, [0., 0., 1., 1.])],
        shade: [0., 128., 255., 0.5],
        ..default()
    };
    render(&mut sheet, &commands, &images);
    filtered(read(1, 0), [64, 128, 192, 255]);
    canvas.clear([0, 0, 0, 255]);
    canvas.rect(0, 0, 1, 2, [255; 4]);
    commands = Commands {
        marks: canvas.display_data().to_vec(),
        ..default()
    };
    render(&mut sheet, &commands, &images);
    filtered(read(0, 1), [188, 188, 188, 255]);
    commands = default();
    render(&mut sheet, &commands, &images);
    assert_eq!(read(0, 2), [0; 4]);
}
