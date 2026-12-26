use super::{
    context,
    description::{DIALOG, FIELDS, Kind, Settings, THEMES},
    dialog::{Display, Layout},
};
use egui::{Context, Event, FullOutput, Id, Pos2, RawInput, Rect, Vec2, vec2};
use egui_software_backend::{BufferMutRef, ColorFieldOrder, EguiSoftwareRender};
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
    for field in FIELDS.iter() {
        let Kind::Scale(scales) = field.kind else {
            continue;
        };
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
        let mut out = frame(&ctx, &mut display(&settings), size, dpi, vec![]);
        let meshes = ctx.tessellate(out.shapes, dpi);
        let (w, h) = ((size.x * dpi) as usize, (size.y * dpi) as usize);
        let mut pixels = vec![[0u8; 4]; w * h];
        let mut renderer = EguiSoftwareRender::new(ColorFieldOrder::Rgba);
        renderer.render(
            &mut BufferMutRef::new(&mut pixels, w, h),
            &meshes,
            &out.textures_delta,
            dpi,
        );
        out.textures_delta.clear();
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
