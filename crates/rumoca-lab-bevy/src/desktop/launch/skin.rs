//! Apply the display palette to newly built simulator panels. World and
//! in-vehicle materials keep their own colors.
use super::{Panel, Picker, Screen, ui};
use bevy::prelude::*;
use rumoca_lab::actions::{Id, PALETTES, Palette};

pub(super) const fn rgb(hex: u32) -> Color {
    let [_, r, g, b] = hex.to_be_bytes();
    Color::srgb_u8(r, g, b)
}

fn themed(raw: Color, palette: &Palette, text: bool) -> Color {
    let key = raw.with_alpha(1.);
    let token = [
        (
            ui::BASE,
            if text {
                palette.on_accent
            } else {
                palette.canvas
            },
        ),
        (ui::CARD, palette.panel),
        (
            ui::FIELD,
            if text {
                palette.on_accent
            } else {
                palette.field
            },
        ),
        (ui::EDGE, palette.line),
        (ui::MINT, palette.accent),
        (ui::TEXT, palette.text),
        (ui::MUTED, palette.muted),
        (ui::HIGHLIGHT, palette.highlight),
    ];
    let value = if key == ui::SELECT {
        rgb(palette.field).mix(&rgb(palette.accent), 0.14)
    } else if let Some((_, hex)) = token.into_iter().find(|(source, _)| *source == key) {
        rgb(hex)
    } else {
        return raw;
    };
    value.with_alpha(raw.alpha())
}

type Paint<'a> = (
    Option<&'a mut BackgroundColor>,
    Option<&'a mut BorderColor>,
    Option<&'a mut TextColor>,
    Option<&'a mut ui::Tint>,
);

pub(super) fn palette(picker: &Picker) -> &'static Palette {
    let theme = picker.overlay.preferences.value(Id::Theme);
    PALETTES
        .iter()
        .find(|p| p.value == theme)
        .unwrap_or(&PALETTES[0])
}

pub(super) fn apply(
    picker: Res<Picker>,
    mut clear: ResMut<ClearColor>,
    panels: Query<Entity, Added<Panel>>,
    children: Query<&Children>,
    mut colors: Query<Paint>,
) {
    if panels.is_empty() {
        return;
    }
    let palette = palette(&picker);
    if picker.screen != Screen::Running {
        clear.0 = rgb(palette.canvas);
    }
    for panel in &panels {
        for entity in children.iter_descendants(panel) {
            let Ok((bg, border, text, tint)) = colors.get_mut(entity) else {
                continue;
            };
            if let Some(mut c) = bg {
                c.0 = themed(c.0, palette, false);
            }
            if let Some(mut c) = tint {
                c.0 = themed(c.0, palette, false);
            }
            if let Some(mut c) = text {
                c.0 = themed(c.0, palette, true);
            }
            if let Some(mut edges) = border {
                let e = &mut *edges;
                for edge in [&mut e.left, &mut e.right, &mut e.top, &mut e.bottom] {
                    *edge = themed(*edge, palette, false);
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn displays_keep_opacity_and_semantic_colors() {
        for theme in PALETTES {
            assert_eq!(themed(ui::BASE, theme, true), rgb(theme.on_accent));
            assert_eq!(
                themed(ui::CARD.with_alpha(0.73), theme, false),
                rgb(theme.panel).with_alpha(0.73)
            );
            assert_eq!(themed(Color::NONE, theme, false), Color::NONE);
        }
    }
}
