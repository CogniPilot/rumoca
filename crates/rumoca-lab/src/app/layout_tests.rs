use super::{
    context,
    description::{DIALOG, FIELDS, Kind, Settings, THEMES},
    dialog::{Display, Layout},
    raster::Raster,
};
use egui::{Context, Event, FullOutput, Id, Pos2, RawInput, Rect, Vec2, vec2};
use egui_software_backend::ColorFieldOrder;
use std::path::Path;

fn display(settings: &Settings) -> Display {
    Display {
        applied: settings.clone(),
        draft: Some(settings.clone()),
        notice: String::new(),
    }
}

fn frame(
    ctx: &Context,
    panel: &mut Display,
    size: Vec2,
    dpi: f32,
    events: Vec<Event>,
) -> FullOutput {
    let screen = Rect::from_min_size(Pos2::ZERO, size);
    let mut raw = RawInput {
        screen_rect: Some(screen),
        events,
        ..Default::default()
    };
    let info = raw.viewports.get_mut(&raw.viewport_id).unwrap();
    info.native_pixels_per_point = Some(dpi);
    ctx.run_ui(raw, |ui| {
        ui.painter()
            .rect_filled(screen, 0., panel.current().colors().canvas);
        panel.show(ui);
        if panel.draft.is_some() {
            check_buttons(ctx, size, panel.current());
        }
    })
}

fn check_buttons(ctx: &Context, size: Vec2, settings: &Settings) {
    let screen = Rect::from_min_size(Pos2::ZERO, size);
    let layout = Layout::new(screen, settings.factor());
    assert!(screen.contains_rect(layout.card));
    assert!(layout.body.bottom() < layout.footer.top());
    let mut previous = layout.footer.left();
    for field in FIELDS.iter().filter(|f| matches!(f.kind, Kind::Action(_))) {
        let response = ctx
            .read_response(Id::unique(("action", field.label)))
            .unwrap();
        let rect = response.rect;
        assert!(
            layout.footer.expand(1.5).contains_rect(rect),
            "{size:?} {} {rect:?} outside {:?}",
            field.label,
            layout.footer
        );
        assert!(
            response.interact_rect.expand(1.).contains_rect(rect),
            "{size:?} clipped {}",
            field.label
        );
        assert!(rect.left() + 1. >= previous && rect.width() >= DIALOG.target);
        assert!(rect.height() >= DIALOG.target - 1.);
        previous = rect.right();
    }
}

#[test]
fn resize_keeps_actions_visible_at_every_text_size_and_density() {
    let ctx = context();
    let sizes = [
        vec2(320., 568.),
        vec2(568., 320.),
        vec2(390., 844.),
        vec2(844., 390.),
        vec2(768., 1024.),
        vec2(1024., 768.),
        vec2(880., 690.),
        vec2(1920., 1080.),
    ];
    let scales = FIELDS
        .iter()
        .find_map(|field| match field.kind {
            Kind::Scale(options) => Some(options),
            _ => None,
        })
        .expect("text scale options");
    for scale in scales {
        let settings = Settings {
            scale: scale.value.into(),
            ..Settings::default()
        };
        let mut panel = display(&settings);
        for dpi in [1., 1.25, 1.5, 2., 3.] {
            for size in sizes {
                let mut output = frame(&ctx, &mut panel, size, dpi, vec![]);
                output.textures_delta.clear();
                assert_eq!(output.pixels_per_point, dpi);
            }
        }
    }
}

#[test]
fn cpu_draws_display_options() {
    let folder = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../target/gui-layout");
    std::fs::create_dir_all(&folder).unwrap();
    for (name, size, dpi, scale, theme) in [
        ("desktop", vec2(880., 690.), 1., "100", 0),
        ("phone", vec2(390., 844.), 2., "150", 1),
        ("landscape", vec2(844., 390.), 2., "125", 2),
        ("tablet", vec2(768., 1024.), 1.5, "125", 0),
    ] {
        let theme = &THEMES[theme];
        let settings = Settings {
            theme: theme.value.into(),
            scale: scale.into(),
            ..Settings::default()
        };
        let ctx = context();
        let out = frame(&ctx, &mut display(&settings), size, dpi, vec![]);
        let (w, h) = ((size.x * dpi) as usize, (size.y * dpi) as usize);
        let mut pixels = vec![[0u8; 4]; w * h];
        Raster::new(ColorFieldOrder::Rgba)
            .draw(&ctx, out, &mut pixels, [w as u32, h as u32], false)
            .unwrap();
        let accent = theme.accent.to_array();
        assert!(
            pixels.iter().filter(|p| **p == accent).count() > 500,
            "{name}"
        );
        image::save_buffer(
            folder.join(format!("{name}.png")),
            bytemuck::cast_slice(&pixels),
            w as u32,
            h as u32,
            image::ColorType::Rgba8,
        )
        .unwrap();
    }
}

#[test]
fn incremental_paint_matches_full_redraw() {
    let ctx = context();
    let mut panel = display(&Settings::default());
    let mut raster = Raster::new(ColorFieldOrder::Bgra);
    let mut reference = Raster::new(ColorFieldOrder::Bgra);
    let mut pixels = Vec::new();
    for (size, dpi) in [(vec2(720., 660.), 1.), (vec2(384., 700.), 1.25)] {
        let [w, h] = [(size.x * dpi) as u32, (size.y * dpi) as u32];
        pixels.resize((w * h) as usize, [0; 4]);
        for step in 0..7 {
            match step {
                0 => panel.edit(),
                2 => panel.draft.as_mut().unwrap().stats = true,
                3 => panel.draft.as_mut().unwrap().scale = "125".into(),
                4 => panel.draft.as_mut().unwrap().theme = "contrast".into(),
                5 => panel.draft = None,
                _ => {}
            }
            let frame = frame(&ctx, &mut panel, size, dpi, vec![]);
            let mut expected = vec![[0u8; 4]; pixels.len()];
            reference
                .draw(&ctx, frame.clone(), &mut expected, [w, h], false)
                .unwrap();
            let area = raster.draw(&ctx, frame, &mut pixels, [w, h], step != 6);
            if let Some(i) = pixels.iter().zip(&expected).position(|(a, b)| a != b) {
                panic!(
                    "DPI {dpi}, step {step}, mismatch at ({}, {}) after {area:?}",
                    i as u32 % w,
                    i as u32 / w
                );
            }
            match step {
                1 => assert!(area.is_none(), "unchanged frame {area:?}"),
                2 => assert!(area.unwrap().height.get() < h / 4),
                0 | 4 | 6 => assert_eq!(area.unwrap().width.get(), w),
                _ => {}
            }
        }
    }
}

#[test]
fn rate_counts_frame_intervals_over_elapsed_time() {
    let mut rate = super::FrameRate::default();
    assert_eq!(rate.sample(3.), None);
    for i in 1..30 {
        assert_eq!(rate.sample(3. + i as f64 / 60.), None);
    }
    assert_eq!(rate.sample(3.5), Some(60));
    assert_eq!(rate.sample(3.9), Some(60));
    assert_eq!(rate.sample(4.), Some(4));
}

#[test]
fn new_counter_glyphs_stay_local_and_changed_images_repaint() {
    let ctx = context();
    let mut raster = Raster::new(ColorFieldOrder::Rgba);
    let mut pixels = vec![[0; 4]; 800 * 600];
    let mut icon = ctx.load_texture(
        "icon",
        egui::ColorImage::filled([4, 4], egui::Color32::WHITE),
        Default::default(),
    );
    let screen = Rect::from_min_size(Pos2::ZERO, vec2(800., 600.));
    for step in 0..3 {
        if step == 2 {
            icon.set(
                egui::ColorImage::filled([4, 4], egui::Color32::RED),
                Default::default(),
            );
        }
        let raw = RawInput {
            screen_rect: Some(screen),
            ..Default::default()
        };
        let output = ctx.run_ui(raw, |ui| {
            let painter = ui.painter();
            painter.rect_filled(screen, 0., egui::Color32::BLACK);
            painter.image(
                icon.id(),
                Rect::from_min_size(Pos2::ZERO, vec2(40., 40.)),
                Rect::from_min_max(Pos2::ZERO, egui::pos2(1., 1.)),
                egui::Color32::WHITE,
            );
            painter.text(
                egui::pos2(780., 30.),
                egui::Align2::RIGHT_CENTER,
                if step == 0 { "60" } else { "59" },
                egui::FontId::monospace(14.),
                egui::Color32::WHITE,
            );
        });
        let area = raster
            .draw(&ctx, output, &mut pixels, [800, 600], true)
            .unwrap();
        match step {
            1 => assert!(area.x > 720 && area.height.get() < 40),
            2 => assert_eq!(pixels[20 * 800 + 20], egui::Color32::RED.to_array()),
            _ => {}
        }
    }
}

#[test]
fn translucent_overlay_removal_restores_alpha_and_opaque_content() {
    let ctx = context();
    let mut raster = Raster::new(ColorFieldOrder::Rgba);
    let mut reference = Raster::new(ColorFieldOrder::Rgba);
    let screen = Rect::from_min_size(Pos2::ZERO, vec2(240., 140.));
    let panel = screen.shrink(12.);
    let mut pixels = vec![[11; 4]; 240 * 140];
    let mut expected = vec![[0; 4]; pixels.len()];
    for step in 0..6 {
        let center = if step == 2 { panel.min } else { panel.center() };
        let frame = ctx.run_ui(
            RawInput {
                screen_rect: Some(screen),
                ..Default::default()
            },
            |ui| {
                let painter = ui.painter();
                if step < 5 {
                    painter.rect_filled(panel, 15., egui::Color32::from_rgb(12, 57, 85));
                }
                if step == 0 || step == 2 || step == 4 {
                    painter.circle_filled(center, 11., egui::Color32::from_black_alpha(110));
                }
            },
        );
        expected.fill([0; 4]);
        reference.draw(&ctx, frame.clone(), &mut expected, [240, 140], false);
        raster.draw(&ctx, frame, &mut pixels, [240, 140], true);
        assert!(pixels == expected, "overlay mismatch at step {step}");
    }
    assert!(pixels.iter().all(|&rgba| rgba == [0; 4]));
}
