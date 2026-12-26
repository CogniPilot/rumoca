use super::{Result, raster::Raster};
use egui::{Context, FullOutput};
use std::num::NonZeroU32;
use wasm_bindgen::JsCast;
use web_sys::{CanvasRenderingContext2d, HtmlCanvasElement, ImageData};
use winit::{platform::web::WindowExtWebSys, window::Window};

pub(super) struct Canvas {
    element: HtmlCanvasElement,
    context: CanvasRenderingContext2d,
    pixels: Vec<[u8; 4]>,
    size: [u32; 2],
}

impl Canvas {
    pub fn new(window: &Window) -> Result<Self> {
        let element = window.canvas().ok_or("Missing Sim canvas")?;
        let context = element
            .get_context("2d")
            .map_err(|_| "Could not open the CPU canvas")?
            .and_then(|c| c.dyn_into().ok())
            .ok_or("Canvas 2D is unavailable")?;
        Ok(Self {
            element,
            context,
            pixels: Vec::new(),
            size: [0, 0],
        })
    }

    pub fn resize(&mut self, width: NonZeroU32, height: NonZeroU32) -> Result<()> {
        let size = [width.get(), height.get()];
        if size != self.size {
            let count = size[0].checked_mul(size[1]).ok_or("Canvas too large")? as usize;
            self.pixels
                .try_reserve(count.saturating_sub(self.pixels.len()))?;
            self.pixels.resize(count, [0; 4]);
            self.element.set_width(size[0]);
            self.element.set_height(size[1]);
            self.size = size;
        }
        Ok(())
    }

    pub fn present(&mut self, raster: &mut Raster, ctx: &Context, frame: FullOutput) -> Result<()> {
        let Some(area) = raster.draw(ctx, frame, &mut self.pixels, self.size, true) else {
            return Ok(());
        };
        // ImageData can borrow complete RGBA rows from Wasm until putImageData returns.
        let [width, _] = self.size;
        let start = (width * area.y) as usize;
        let end = start + (width * area.height.get()) as usize;
        let rows = bytemuck::cast_slice(&self.pixels[start..end]);
        #[cfg(not(target_feature = "atomics"))]
        let image = ImageData::new_with_u8_clamped_array(wasm_bindgen::Clamped(rows), width);
        #[cfg(target_feature = "atomics")]
        let image = ImageData::new_with_js_u8_clamped_array(
            &web_sys::js_sys::Uint8ClampedArray::from(rows),
            width,
        );
        let image = image.map_err(|_| "Could not prepare canvas pixels")?;
        self.context
            .put_image_data_with_dirty_x_and_dirty_y_and_dirty_width_and_dirty_height(
                &image,
                0.,
                area.y.into(),
                area.x.into(),
                0.,
                area.width.get().into(),
                area.height.get().into(),
            )
            .map_err(|_| "Could not display canvas pixels")?;
        Ok(())
    }
}
