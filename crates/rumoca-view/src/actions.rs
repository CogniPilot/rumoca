//! Shared commands, menu hierarchy and shortcuts from Rumoca.GUI.Default.
mod generated;
pub use generated::Id;
use generated::WIDGETS;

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
