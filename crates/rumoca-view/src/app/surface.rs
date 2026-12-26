use egui::{Context, FullOutput};
use egui_software_backend::{BufferMutRef, ColorFieldOrder, EguiSoftwareRender};
use std::{num::NonZeroU32, sync::Arc};
use winit::window::Window;

pub enum Surface {
    Cpu(
        softbuffer::Surface<Arc<Window>, Arc<Window>>,
        Box<EguiSoftwareRender>,
    ),
    #[cfg(feature = "gpu")]
    Gpu(Box<egui_wgpu::winit::Painter>),
}
impl Surface {
    pub fn cpu(window: &Arc<Window>) -> super::Result<Self> {
        let display = softbuffer::Context::new(window.clone())?;
        let surface = softbuffer::Surface::new(&display, window.clone())?;
        Ok(Self::Cpu(
            surface,
            Box::new(EguiSoftwareRender::new(ColorFieldOrder::Bgra)),
        ))
    }
    #[cfg(feature = "gpu")]
    pub async fn gpu(ctx: Context, window: &Arc<Window>) -> super::Result<Self> {
        let mut painter =
            egui_wgpu::winit::Painter::new(ctx, Default::default(), false, Default::default())
                .await;
        painter
            .set_window(egui::ViewportId::ROOT, Some(window.clone()))
            .await?;
        Ok(Self::Gpu(Box::new(painter)))
    }
    pub fn name(&self) -> &'static str {
        match self {
            Self::Cpu(..) => "CPU",
            #[cfg(feature = "gpu")]
            Self::Gpu(..) => "GPU",
        }
    }
    pub fn resize(&mut self, window: &Window) -> super::Result<()> {
        let size = window.inner_size();
        if let (Some(w), Some(h)) = (NonZeroU32::new(size.width), NonZeroU32::new(size.height)) {
            match self {
                Self::Cpu(buffer, _) => buffer.resize(w, h)?,
                #[cfg(feature = "gpu")]
                Self::Gpu(p) => p.on_window_resized(egui::ViewportId::ROOT, w, h),
            }
        }
        Ok(())
    }
    pub fn present(
        &mut self,
        _window: &Arc<Window>,
        ctx: &Context,
        output: FullOutput,
    ) -> super::Result<()> {
        let scale = output.pixels_per_point;
        let meshes = ctx.tessellate(output.shapes, scale);
        match self {
            Self::Cpu(surface, renderer) => {
                let mut buffer = surface.buffer_mut()?;
                let (width, height) = (
                    buffer.width().get() as usize,
                    buffer.height().get() as usize,
                );
                let mut pixels =
                    BufferMutRef::new(bytemuck::cast_slice_mut(&mut buffer), width, height);
                let mut textures = output.textures_delta;
                renderer.render(&mut pixels, &meshes, &textures, scale);
                textures.clear();
                buffer.present()?;
            }
            #[cfg(feature = "gpu")]
            Self::Gpu(p) => {
                let mut textures = output.textures_delta;
                p.paint_and_update_textures(
                    egui::ViewportId::ROOT,
                    scale,
                    [0., 0., 0., 1.],
                    &meshes,
                    &mut textures,
                    Vec::new(),
                    _window,
                );
            }
        }
        Ok(())
    }
}
