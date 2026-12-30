#[cfg(target_arch = "wasm32")]
mod canvas;
mod description;
mod dialog;
#[cfg(test)]
mod layout_tests;
#[cfg(any(feature = "local", target_arch = "wasm32"))]
mod live;
mod raster;
mod store;
mod surface;
use dialog::Display;
use egui::{Align2, Context, FontId, Rect, Stroke, Ui, vec2};
use std::sync::Arc;
use surface::Surface;
use winit::{
    application::ApplicationHandler,
    dpi::LogicalSize,
    event::WindowEvent,
    event_loop::{ActiveEventLoop, EventLoop},
    window::{Window, WindowId},
};
type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
fn context() -> Context {
    let ctx = Context::default();
    let mut fonts = egui::FontDefinitions::empty();
    fonts.font_data.insert(
        "Liberation Sans".into(),
        egui::FontData::from_static(crate::UI_FONT).into(),
    );
    for family in [egui::FontFamily::Proportional, egui::FontFamily::Monospace] {
        fonts
            .families
            .insert(family, vec!["Liberation Sans".into()]);
    }
    ctx.set_fonts(fonts);
    ctx
}

#[derive(Default)]
struct FrameRate {
    start: Option<f64>,
    frames: u32,
    fps: Option<u32>,
}

impl FrameRate {
    fn label(&mut self, ui: &Ui, device: &str, enabled: bool) -> String {
        if !enabled {
            *self = Self::default();
            return device.to_owned();
        }
        ui.ctx().request_repaint();
        match self.sample(ui.input(|i| i.time)) {
            Some(fps) => format!("{device}   {fps} FPS"),
            None => device.to_owned(),
        }
    }

    fn sample(&mut self, now: f64) -> Option<u32> {
        let elapsed = now - *self.start.get_or_insert(now);
        if elapsed >= 0.5 {
            self.fps = Some((f64::from(self.frames) / elapsed).round() as u32);
            self.frames = 0;
            self.start = Some(now);
        }
        self.frames += 1;
        self.fps
    }
}

struct View {
    input: egui_winit::State,
    target: Surface,
    window: Arc<Window>,
    display: Display,
    icons: [egui::TextureHandle; 2],
    rate: FrameRate,
    #[cfg(any(feature = "local", target_arch = "wasm32"))]
    session: Option<live::Session>,
}
impl View {
    async fn new(window: Arc<Window>, display: Display) -> Result<Self> {
        let ctx = context();
        #[cfg(feature = "gpu")]
        let mut display = display;
        #[cfg(feature = "gpu")]
        let target = if display.applied.device != "cpu" {
            match Surface::gpu(ctx.clone(), &window).await {
                Ok(device) => device,
                Err(e) => {
                    display.notice = format!("CPU fallback: {e}");
                    Surface::cpu(&window)?
                }
            }
        } else {
            Surface::cpu(&window)?
        };
        #[cfg(not(feature = "gpu"))]
        let target = Surface::cpu(&window)?;
        let icons = [false, true].map(|daylight| {
            let size = crate::appearance::LAB_ICON_SIZE as usize;
            let pixels = crate::appearance::lab_icon(daylight);
            ctx.load_texture(
                "Rumoca Lab",
                egui::ColorImage::from_rgba_unmultiplied([size, size], &pixels),
                egui::TextureOptions::LINEAR,
            )
        });
        let input = egui_winit::State::new(
            ctx,
            egui::ViewportId::ROOT,
            &window,
            Some(window.scale_factor() as f32),
            None,
            None,
        );
        window.request_redraw();
        Ok(Self {
            input,
            window,
            target,
            icons,
            rate: FrameRate::default(),
            #[cfg(any(feature = "local", target_arch = "wasm32"))]
            session: None,
            display,
        })
    }
    fn ui(&mut self, ui: &mut Ui) {
        #[cfg(any(feature = "local", target_arch = "wasm32"))]
        if let Some(session) = &mut self.session {
            session.show(ui, &mut self.display, self.target.name());
            return;
        }
        let rect = ui.max_rect();
        let settings = self.display.current();
        let t = settings.colors();
        let p = ui.painter();
        p.rect_filled(rect, 0., t.canvas);
        let step = 40.;
        let grid = Stroke::new(1., t.line.gamma_multiply(0.24));
        for x in 0..=(rect.width() / step) as usize {
            p.vline(x as f32 * step, rect.y_range(), grid);
        }
        for y in 0..=(rect.height() / step) as usize {
            p.hline(rect.x_range(), y as f32 * step, grid);
        }
        let header_clear = self.display.draft.is_none()
            || dialog::Layout::new(rect, settings.factor()).card.top() >= rect.top() + 54.;
        if header_clear {
            let header = rect.min + vec2(22., 32.);
            p.image(
                self.icons[usize::from(settings.theme == "daylight")].id(),
                Rect::from_center_size(header + vec2(16., 0.), vec2(32., 32.)),
                Rect::from_min_max(egui::Pos2::ZERO, egui::pos2(1., 1.)),
                egui::Color32::WHITE,
            );
            p.text(
                header + vec2(44., 0.),
                Align2::LEFT_CENTER,
                "Rumoca Lab",
                FontId::proportional(19.),
                t.text,
            );
            let device = self.rate.label(ui, self.target.name(), settings.stats);
            p.text(
                rect.right_top() + vec2(-22., 32.),
                Align2::RIGHT_CENTER,
                device,
                FontId::monospace(14.),
                t.accent,
            );
        }
        if self.display.draft.is_some() {
            self.display.show(ui);
        } else {
            let r = Rect::from_center_size(rect.center(), vec2(220., 50.));
            let hit = ui.interact(r, egui::Id::unique("display"), egui::Sense::click());
            p.rect_filled(r, 9., t.accent);
            p.text(
                r.center(),
                Align2::CENTER_CENTER,
                description::DIALOG.label,
                FontId::proportional(16. * settings.factor()),
                t.on_accent,
            );
            p.text(
                r.center() + vec2(0., 54.),
                Align2::CENTER_CENTER,
                &self.display.notice,
                FontId::proportional(15.),
                t.text,
            );
            if hit.clicked() || ui.input(|i| i.key_pressed(egui::Key::Enter)) {
                self.display.edit();
                ui.ctx().request_repaint();
            }
        }
    }
    fn draw(&mut self) -> Result<()> {
        let size = self.window.inner_size();
        if size.width == 0 || size.height == 0 {
            return Ok(());
        }
        let raw = self.input.take_egui_input(&self.window);
        let ctx = self.input.egui_ctx().clone();
        let mut output = ctx.run_ui(raw, |ui| self.ui(ui));
        self.input
            .handle_platform_output(&self.window, std::mem::take(&mut output.platform_output));
        if output
            .viewport_output
            .get(&egui::ViewportId::ROOT)
            .is_some_and(|v| v.repaint_delay.is_zero())
        {
            self.window.request_redraw();
        }
        self.target.present(&self.window, &ctx, output)?;
        #[cfg(any(feature = "local", target_arch = "wasm32"))]
        if let Some(session) = &mut self.session {
            session.meter.presented();
        }
        Ok(())
    }
}
#[derive(Default)]
struct App {
    view: std::rc::Rc<std::cell::RefCell<Option<View>>>,
    device: Option<String>,
    #[cfg(any(feature = "local", target_arch = "wasm32"))]
    session: Option<live::Session>,
    id: Option<WindowId>,
}
impl App {
    fn start(&mut self, events: &ActiveEventLoop, display: Display) -> Result<()> {
        let attrs = Window::default_attributes()
            .with_title("Rumoca Lab")
            .with_inner_size(LogicalSize::new(880, 690));
        #[cfg(target_arch = "wasm32")]
        let attrs = {
            use wasm_bindgen::JsCast;
            use winit::platform::web::WindowAttributesExtWebSys;
            let document = web_sys::window().unwrap().document().unwrap();
            let old = document.get_element_by_id("sim").unwrap();
            let canvas = old
                .clone_node()
                .unwrap()
                .dyn_into::<web_sys::HtmlCanvasElement>()
                .unwrap();
            old.parent_node()
                .unwrap()
                .replace_child(&canvas, &old)
                .unwrap();
            attrs.with_canvas(Some(canvas))
        };
        let window = Arc::new(events.create_window(attrs)?);
        self.id = Some(window.id());
        let slot = self.view.clone();
        #[cfg(any(feature = "local", target_arch = "wasm32"))]
        let session = self.session.take();
        let start = async move {
            let mut view = View::new(window, display).await?;
            #[cfg(any(feature = "local", target_arch = "wasm32"))]
            {
                view.session = session;
            }
            view.window.request_redraw();
            view.target.resize(&view.window)?;
            *slot.borrow_mut() = Some(view);
            Ok::<_, Box<dyn std::error::Error>>(())
        };
        #[cfg(not(target_arch = "wasm32"))]
        {
            pollster::block_on(start)?;
        }
        #[cfg(target_arch = "wasm32")]
        wasm_bindgen_futures::spawn_local(async move {
            if let Err(error) = start.await {
                let doc = web_sys::window().unwrap().document().unwrap();
                let node = doc.get_element_by_id("sim").unwrap();
                node.set_outer_html(
                    "<p>Could not open the display. <a href='?gui=cpu'>Try CPU drawing</a></p>",
                );
                web_sys::console::error_1(&error.to_string().into());
            }
        });
        Ok(())
    }
}
impl ApplicationHandler for App {
    fn resumed(&mut self, events: &ActiveEventLoop) {
        if self.id.is_some() {
            return;
        }
        let mut display = Display::default();
        if let Some(device) = &self.device {
            display.applied.device = device.clone();
            display.edit();
        }
        #[cfg(any(feature = "local", target_arch = "wasm32"))]
        if self.session.is_some() {
            display.draft = None;
        }
        if let Err(e) = self.start(events, display) {
            eprintln!("Could not open Rumoca Lab: {e}");
            events.exit();
        }
    }
    fn window_event(&mut self, events: &ActiveEventLoop, id: WindowId, event: WindowEvent) {
        if self.id != Some(id) {
            return;
        }
        let mut guard = self.view.borrow_mut();
        let Some(view) = guard.as_mut() else {
            return;
        };
        #[cfg(any(feature = "local", target_arch = "wasm32"))]
        if let Some(session) = &mut view.session {
            session.input(&event, view.display.draft.is_some());
        }
        let response = view.input.on_window_event(&view.window, &event);
        if response.repaint && !matches!(event, WindowEvent::RedrawRequested) {
            view.window.request_redraw();
        }
        let previous = view.display.applied.device.clone();
        let result = match event {
            WindowEvent::CloseRequested => {
                events.exit();
                return;
            }
            WindowEvent::Resized(_) => {
                view.window.request_redraw();
                view.target.resize(&view.window)
            }
            WindowEvent::RedrawRequested => view.draw(),
            _ => return,
        };
        if let Err(e) = result {
            eprintln!("Display error: {e}");
            events.exit();
            return;
        }
        if previous != view.display.applied.device {
            let view = guard.take().unwrap();
            #[cfg(any(feature = "local", target_arch = "wasm32"))]
            {
                self.session = view.session;
                if let Some(session) = &mut self.session {
                    session.display_changed();
                }
            }
            let display = view.display;
            drop(guard);
            if let Err(e) = self.start(events, display) {
                eprintln!("Display error: {e}");
                events.exit();
            }
        }
    }
}
#[cfg(not(target_arch = "wasm32"))]
pub fn run() -> Result<()> {
    use clap::Parser;
    #[derive(Parser)]
    struct Cli {
        #[command(subcommand)]
        command: Option<crate::hardware::Command>,
        #[arg(long,value_parser=["auto","cpu","gpu"])]
        gui: Option<String>,
        #[cfg(feature = "local")]
        #[command(flatten)]
        selection: live::Selection,
    }
    let args = Cli::parse();
    if let Some(command) = args.command {
        return command.run();
    }
    let mut app = App {
        device: args.gui,
        #[cfg(feature = "local")]
        session: live::native(args.selection)?,
        ..App::default()
    };
    EventLoop::new()?.run_app(&mut app)?;
    Ok(())
}
#[cfg(target_arch = "wasm32")]
#[wasm_bindgen::prelude::wasm_bindgen(start)]
pub async fn web() -> std::result::Result<(), wasm_bindgen::JsValue> {
    use winit::platform::web::EventLoopExtWebSys;
    let search = web_sys::window()
        .unwrap()
        .location()
        .search()
        .unwrap_or_default();
    let args = web_sys::UrlSearchParams::new_with_str(&search)?;
    let device = args
        .get("gui")
        .filter(|s| ["cpu", "gpu", "auto"].contains(&s.as_str()));
    let session = match live::web(&args).await {
        Ok(session) => session,
        Err(error) => {
            if let Some(body) = web_sys::window()
                .and_then(|w| w.document())
                .and_then(|d| d.body())
            {
                body.set_text_content(Some(&error));
            }
            return Err(error.into());
        }
    };
    EventLoop::new().unwrap().spawn_app(App {
        device,
        session,
        ..App::default()
    });
    Ok(())
}
