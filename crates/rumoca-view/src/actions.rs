//! Shared commands, menu hierarchy and shortcuts from Rumoca.GUI.Default.
mod generated;
use generated::WIDGETS;
pub use generated::{Id, LAYOUT, PHASES, Phase, RANGES, TIMELINE};

pub struct SessionLayout {
    pub heading_width: f32,
    pub dock_width: f32,
    pub margin: f32,
    pub dock_height: f32,
    pub panel_inset: f32,
    pub tab_height: f32,
    pub tab_gap: f32,
    pub min_map_height: f32,
    pub min_timeline_height: f32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Pattern {
    Vertical,
    Diagonal,
    Grid,
    Wave,
    Checker,
    Pulse,
    Dash,
    Dots,
}

pub struct PhaseStyle {
    pub phase: Phase,
    pub label: &'static str,
    pub color: u32,
    pub pattern: Pattern,
}

impl PhaseStyle {
    /// One repeated swatch for both a phase's legend and its measured work.
    pub fn pixel(&self, x: u32, y: u32) -> [u8; 4] {
        let [_, r, g, b] = self.color.to_be_bytes();
        let ink = match self.pattern {
            Pattern::Vertical => x % 6 < 2,
            Pattern::Diagonal => (x + y) % 8 < 2,
            Pattern::Grid => x.is_multiple_of(6) || y.is_multiple_of(6),
            Pattern::Wave => y % 6 == [2, 1, 1, 2, 3, 4, 4, 3][x as usize % 8],
            Pattern::Checker => x % 6 < 3 && y % 6 < 3,
            Pattern::Pulse => match x % 8 {
                0 | 4 => y % 6 == 3,
                2 | 6 => true,
                _ => y % 6 == 1 + 3 * (x % 8 > 3) as u32,
            },
            Pattern::Dash => x % 8 < 5 && y % 6 == 3,
            Pattern::Dots => x % 6 < 2 && y % 6 < 2,
        };
        if ink {
            [34, 57, 69, 255]
        } else {
            [r, g, b, 255]
        }
    }
}

pub struct TimeRange {
    pub duration_ms: u32,
    pub label: &'static str,
    pub hold: &'static str,
}

pub struct TimelineStyle {
    pub width: u32,
    pub target_hz: u32,
    pub initial_ms: u32,
    pub idle_color: u32,
    pub move_label: &'static str,
    pub move_hint: &'static str,
    pub bars: &'static str,
    pub peak: &'static str,
    pub lane: &'static str,
    pub waiting: &'static str,
    pub idle: &'static str,
    pub legend: &'static str,
    pub frame: &'static str,
    pub workers: &'static str,
}

pub struct Choice {
    pub label: &'static str,
    pub value: &'static str,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Role {
    Tab,
    Toggle,
    Button,
    Group,
    Selector,
    Link,
}

pub struct Widget {
    pub id: Id,
    pub label: &'static str,
    pub role: Role,
    pub key: &'static str,
    pub active_label: &'static str,
    pub href: &'static str,
    pub requires_service: &'static str,
    pub choice_source: &'static str,
    pub initial_value: &'static str,
    pub shortcut: &'static str,
    pub pinned: bool,
    pub choices: &'static [Choice],
    section: Id,
    row: usize,
}

impl Id {
    pub fn widget(self) -> &'static Widget {
        &WIDGETS[self as usize]
    }

    pub fn children(self) -> Vec<Self> {
        let mut ids: Vec<_> = WIDGETS
            .iter()
            .filter_map(|w| (w.section == self).then_some(w.id))
            .collect();
        ids.sort_by_key(|id| id.widget().row);
        ids
    }

    pub fn parent(self) -> Option<Id> {
        match self {
            Self::Root | Self::Header => None,
            _ => Some(self.widget().section).filter(|id| *id != Self::Root),
        }
    }

    pub fn shortcuts() -> impl Iterator<Item = Id> {
        WIDGETS
            .iter()
            .filter_map(|w| (!w.shortcut.is_empty()).then_some(w.id))
    }

    pub fn key_binding(key: &str) -> Option<Self> {
        WIDGETS
            .iter()
            .find_map(|w| (!key.is_empty() && w.key == key).then_some(w.id))
    }

    pub fn caption(self, active: bool) -> String {
        let w = self.widget();
        let mut label = if active && !w.active_label.is_empty() {
            w.active_label
        } else {
            w.label
        }
        .to_owned();
        if !w.key.is_empty() {
            let key = w.key.strip_prefix("Key").unwrap_or(w.key);
            label.push_str(&format!(" ({key})"));
        }
        label
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn widget_order_and_selector_defaults_are_valid() {
        for w in WIDGETS {
            assert_eq!(w.id.widget().id, w.id);
            assert!(w.section.children().contains(&w.id));
            if w.role == Role::Selector && w.choice_source.is_empty() {
                assert!(
                    w.choices.iter().any(|opt| opt.value == w.initial_value),
                    "{:?}",
                    w.id
                );
            }
            if !w.key.is_empty() {
                assert_eq!(Id::key_binding(w.key), Some(w.id));
            }
        }
    }
}
