//! Typed readouts consume a single committed sample, including the display's own local state.
use super::{
    Deck, Entry, Page, Reader,
    drawing::{AMBER, Color, GREEN, Image, ink},
    instruments::NumberValue,
    panel::{self, SCRATCH},
};
use std::fmt::Write;

#[derive(PartialEq, Eq, Clone, Copy)]
pub(super) enum Source {
    Data(Entry),
    Screen(Page),
}

pub(super) enum Visibility {
    Always,
    Braking,
    Released,
    Nonnegative,
}

pub(super) struct Row {
    pub page: Source,
    pub x: f32,
    pub y: f32,
    pub size: f32,
    pub pen: Color,
    pub visible: Visibility,
    pub caption: &'static str,
    pub first: Option<&'static Field>,
    pub separator: &'static str,
    pub second: Option<&'static Field>,
    pub suffix: &'static str,
}

pub(super) enum Field {
    Number(Number),
    State(State),
    Caption(&'static str),
}

pub(super) struct Number {
    pub signal: &'static str,
    pub factor: f32,
    pub divisor: f32,
    pub suffix: &'static str,
    pub places: usize,
    pub padding: usize,
    pub zero_pad: bool,
    pub signed: bool,
    pub modulo: u32,
    pub convertible: bool,
    pub metric_factor: f32,
    pub metric_divisor: f32,
    pub metric_suffix: &'static str,
    pub metric_places: usize,
}

pub(super) struct State {
    pub signal: &'static str,
    pub lower: f32,
    pub upper: f32,
    pub low: &'static str,
    pub middle: &'static str,
    pub high: &'static str,
}

impl Number {
    fn append(&self, text: &mut String, value: f32, metric: bool) {
        let (factor, divisor, suffix, places) = if self.convertible && metric {
            (
                self.metric_factor,
                self.metric_divisor,
                self.metric_suffix,
                self.metric_places,
            )
        } else {
            (self.factor, self.divisor, self.suffix, self.places)
        };
        let v = NumberValue::Input {
            reading: value,
            factor,
            divisor,
            period: self.modulo as f32,
            unsigned: 0.,
        }
        .project()
        .value;
        let width = self.padding;
        let _ = match (self.zero_pad, self.signed) {
            (true, false) => write!(text, "{v:0width$.places$}"),
            (false, false) => write!(text, "{v:width$.places$}"),
            (false, true) => write!(text, "{v:+width$.places$}"),
            (true, true) => write!(text, "{v:+0width$.places$}"),
        };
        text.push_str(suffix);
    }
}

impl Field {
    fn append(&self, text: &mut String, read: &Reader<'_>, metric: bool) {
        match self {
            Self::Caption(label) => text.push_str(label),
            Self::Number(n) => n.append(text, read(n.signal), metric),
            Self::State(s) => {
                let v = read(s.signal);
                text.push_str(if v < s.lower {
                    s.low
                } else if v > s.upper {
                    s.high
                } else {
                    s.middle
                });
            }
        }
    }
}

impl Row {
    fn shown(&self, read: &Reader<'_>) -> bool {
        match self.visible {
            Visibility::Always => true,
            Visibility::Braking => panel::BRAKE.active(read),
            Visibility::Released => !panel::BRAKE.active(read),
            Visibility::Nonnegative => {
                matches!(self.first,Some(Field::Number(n)) if read(n.signal)>=0.)
            }
        }
    }

    fn format(&self, text: &mut String, read: &Reader<'_>, metric: bool) {
        text.clear();
        text.push_str(self.caption);
        if let Some(first) = self.first {
            first.append(text, read, metric);
        }
        text.push_str(self.separator);
        if let Some(second) = self.second {
            second.append(text, read, metric);
        }
        text.push_str(self.suffix);
    }
}

fn data_size(text: &str, size: f32) -> f32 {
    (SCRATCH.fit / text.chars().count().max(1) as f32).min(size)
}

pub(super) fn rows(img: &mut Image, page: Source, read: &Reader<'_>, metric: bool) {
    let mut text = String::with_capacity(32);
    for r in panel::ROWS
        .iter()
        .filter(|r| r.page == page && r.shown(read))
    {
        r.format(&mut text, read, metric);
        let size = if matches!(page, Source::Data(_)) {
            data_size(&text, r.size)
        } else {
            r.size
        };
        img.text(r.x, r.y, size, r.pen, &text);
    }
}

impl Deck {
    pub(super) fn draw_data(&self, img: &mut Image, read: &Reader<'_>) {
        img.clear(ink(SCRATCH.background as u32));
        let field = self.entry.editor();
        if field.digits == 0 {
            rows(img, Source::Data(self.entry), read, false);
            return;
        }
        let mut label = field.caption;
        let mut hint = field.hint;
        if self.entry == Entry::Com2 && self.armed {
            if self.radios[1] == panel::TEAM_CHANNEL[self.team] {
                label = panel::TEAM_LABEL[self.team];
            }
            hint = panel::TEAM_TUNE[self.team];
        }
        let value = match self.entry {
            Entry::Com1 => Some(self.radios[0]),
            Entry::Com2 => Some(self.radios[1]),
            Entry::Code => Some(self.code),
            Entry::Heading => self.heading,
            Entry::Course => self.course,
            Entry::Speed => self.speed,
            Entry::Altitude => self.altitude,
            _ => None,
        };
        let mut title = format!("{label} {}", field.prefix);
        if let Some(value) = value {
            let _ = write!(&mut title, "{value:0width$}", width = field.digits);
        } else {
            title.push_str(SCRATCH.missing);
        }
        let scratch = format!("{}{}{}", SCRATCH.before, self.digits, SCRATCH.after);
        if self.error {
            hint = SCRATCH.invalid;
        }
        for (i, text) in [title.as_str(), &scratch, hint].into_iter().enumerate() {
            img.text(
                SCRATCH.x,
                SCRATCH.y + SCRATCH.spacing * i as f32,
                data_size(text, SCRATCH.size),
                if self.error { AMBER } else { GREEN },
                text,
            );
        }
    }
}
