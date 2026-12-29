//! Interpret the shared panel actions. Physical key numbers belong to the deck definition.
use super::{Deck, Entry, Page, Reader, Screen, panel};
use panel::{ADJUST, BEZEL, EDITORS, PAGES, RANGES};

#[derive(Clone, Copy)]
pub(super) enum Action {
    Show(Page),
    TogglePage(Page, Page),
    RightToggle(Page, Page),
    Primary(Page, Page),
    Pair(Page, Page),
    Next,
    RightNext(Page),
    Swap,
    Brighter,
    Dimmer,
    ZoomOut(Page),
    ZoomIn(Page),
    Power,
    Metric,
    TrackUp(Page),
    Reset,
    Simple,
    Test,
    Entry(Entry),
    Encoder(Entry),
    Type(u8),
    Sequence,
    Send(&'static str, &'static str, bool),
    Acknowledge,
    Intensity,
    Backlight,
    Gain,
    Contrast,
    Lamp,
    Flood,
    Declutter,
    Brightness,
    TestAll,
}

pub(super) struct Button {
    pub indicator: bool,
    pub label: &'static str,
    pub caption: &'static str,
    pub alternate: &'static str,
    pub action: Action,
}

pub(super) struct Editor {
    pub page: Entry,
    pub sequence: usize,
    pub shortcut: u8,
    pub caption: &'static str,
    pub prefix: &'static str,
    pub hint: &'static str,
    pub digits: usize,
    pub minimum: u32,
    pub maximum: u32,
    pub period: u32,
    pub octal: bool,
    pub submit: &'static str,
}

impl Entry {
    pub(super) fn editor(self) -> &'static Editor {
        EDITORS
            .iter()
            .find(|e| e.page == self)
            .expect("validated data pages")
    }
}

impl Editor {
    fn normalized(&self, value: u32) -> u32 {
        value.checked_rem(self.period).unwrap_or(value)
    }

    fn parse(&self, digits: &str) -> Option<u32> {
        if self.octal && (digits.len() != self.digits || digits.bytes().any(|b| b >= b'8')) {
            return None;
        }
        let value = digits.parse::<u32>().ok()?;
        (self.minimum..=self.maximum)
            .contains(&value)
            .then(|| self.normalized(value))
    }
}

fn location(id: usize) -> (usize, usize) {
    if (1..=2 * BEZEL).contains(&id) {
        ((id - 1) / BEZEL, (id - 1) % BEZEL + 1)
    } else {
        (0, id)
    }
}

pub fn description(id: usize) -> &'static str {
    panel::button(location(id).1).map_or("", |key| key.label)
}

fn dim(setting: &mut f32, minimum: f32) {
    *setting = if *setting > minimum {
        (*setting - ADJUST).max(minimum)
    } else {
        1.
    };
}

impl Deck {
    fn bezel(&self, id: usize) -> Option<(&'static str, &'static str, &'static str, bool)> {
        if !self.armed || self.test || !(1..=2 * BEZEL).contains(&id) {
            return None;
        }
        let (side, slot) = location(id);
        let screen = self.screens[side];
        if !screen.powered || screen.test {
            return None;
        }
        panel::key(screen.page, slot)
    }

    pub fn hint(&self, id: usize) -> &'static str {
        if let Some(key) = self.bezel(id) {
            return key.1;
        }
        let Some(key) = panel::button(location(id).1) else {
            return "";
        };
        match key.action {
            Action::Entry(Entry::Com2) if self.armed => panel::TEAM_HINT[self.team],
            Action::Primary(..) if self.armed => panel::MODE_HINT,
            _ => key.label,
        }
    }

    pub fn hold(&self, id: usize) -> Option<&'static str> {
        self.bezel(id).filter(|key| key.3).map(|key| key.2)
    }

    pub(super) fn selected(&self, id: usize, read: &Reader<'_>) -> bool {
        use Action::*;
        let (side, slot) = location(id);
        let Some(key) = panel::button(slot) else {
            return false;
        };
        if !key.indicator {
            return false;
        }
        let [left, right] = self.screens;
        let screen = self.screens[side];
        match key.action {
            Show(page) => screen.showing(page),
            TogglePage(a, b) => screen.showing(a) || screen.showing(b),
            RightToggle(_, page) | RightNext(page) => right.showing(page),
            Primary(..) if self.armed => left.showing(panel::GAME_PAGE),
            Primary(a, b) | Pair(a, b) => left.showing(a) && right.showing(b),
            Entry(page) | Encoder(page) => self.entry == page,
            Acknowledge => self.alerts & !self.acknowledged != 0,
            Send(_, signal, inverted) => (read(signal) > 0.) != inverted,
            Power => screen.powered,
            Metric => screen.metric,
            TrackUp(_) => screen.track_up,
            Test => screen.test,
            Simple => screen.simple,
            Lamp => self.lamp,
            Flood => self.flood > 0.,
            Declutter => self.simple,
            Brightness => left.brightness == 1.,
            Intensity => self.symbol > 0.,
            TestAll => self.test,
            Backlight => self.dimmer > 0.,
            _ => false,
        }
    }

    /// Forward physical switches through the normal keyboard interlocks.
    pub fn activate(&mut self, id: usize) -> Option<&'static str> {
        if let Some(key) = self.bezel(id) {
            return Some(key.2);
        }
        let (side, slot) = location(id);
        let action = panel::button(slot)?.action;
        let screen = &mut self.screens[side];
        use Action::*;
        match action {
            Show(page) => screen.show(page),
            TogglePage(a, b) => screen.toggle(a, b),
            RightToggle(a, b) => self.screens[1].toggle(a, b),
            Primary(a, b) | Pair(a, b) => {
                let game = matches!(action, Primary(..)) && self.armed;
                self.screens[0].show(if game { panel::GAME_PAGE } else { a });
                self.screens[1].show(b);
            }
            Next => screen.next(self.armed),
            RightNext(_) => self.screens[1].next(self.armed),
            Swap => self.screens.swap(0, 1),
            Brighter => screen.brightness = (screen.brightness + ADJUST).min(1.),
            Dimmer => screen.brightness = (screen.brightness - ADJUST).max(ADJUST),
            ZoomOut(page) | ZoomIn(page) => {
                let i = screen.range.unwrap_or_else(|| Screen::auto_range(0.));
                screen.range = Some(if matches!(action, ZoomOut(_)) {
                    (i + 1).min(RANGES.len() - 1)
                } else {
                    i.saturating_sub(1)
                });
                screen.show(page);
            }
            Power => screen.powered = !screen.powered,
            Metric => screen.metric = !screen.metric,
            TrackUp(page) => {
                screen.track_up = !screen.track_up;
                screen.show(page);
            }
            Reset => *screen = Screen::new(side),
            Simple => screen.simple = !screen.simple,
            Test => {
                screen.test = !screen.test;
                screen.powered = true;
            }
            Entry(page) => self.select(if self.entry == page {
                panel::HOME
            } else {
                page
            }),
            Encoder(page) => self.encoder(page),
            Type(key) => return self.type_key(key),
            Sequence => {
                let next = self.entry.editor().sequence.max(1) + 1;
                self.select(
                    EDITORS
                        .iter()
                        .find(|e| e.sequence == next)
                        .map_or(panel::HOME, |e| e.page),
                );
            }
            Send(code, ..) => return Some(code),
            Acknowledge => self.acknowledged = self.alerts,
            Intensity => dim(&mut self.symbol, 0.),
            Backlight => dim(&mut self.dimmer, 0.),
            Gain => dim(&mut self.gain, ADJUST),
            Contrast => dim(&mut self.contrast, ADJUST),
            Lamp => self.lamp = !self.lamp,
            Flood => dim(&mut self.flood, 0.),
            Declutter => self.simple = !self.simple,
            Brightness => {
                dim(&mut self.screens[0].brightness, ADJUST);
                self.screens[1].brightness = self.screens[0].brightness;
            }
            TestAll => self.test = !self.test,
        }
        None
    }

    fn reference(&mut self, page: Entry) -> Option<&mut Option<u32>> {
        match page {
            Entry::Heading => Some(&mut self.heading),
            Entry::Course => Some(&mut self.course),
            Entry::Speed => Some(&mut self.speed),
            Entry::Altitude => Some(&mut self.altitude),
            _ => None,
        }
    }

    fn encoder(&mut self, page: Entry) {
        if self.entry == page
            && let Some(value) = self.reference(page)
        {
            *value = Some(page.editor().normalized(value.unwrap_or(0) + panel::STEP));
        }
        self.select(page);
    }

    fn select(&mut self, entry: Entry) {
        self.entry = entry;
        self.digits.clear();
        self.error = false;
    }

    fn type_key(&mut self, key: u8) -> Option<&'static str> {
        self.error = false;
        if key == b'R' {
            if self.digits.pop().is_none() {
                self.select(panel::HOME);
            }
        } else if key == b'E' {
            let submit = self.entry.editor().submit;
            if !submit.is_empty() {
                return Some(submit);
            }
            self.enter();
        } else if self.entry == panel::LIST {
            self.select(
                EDITORS
                    .iter()
                    .find(|e| e.shortcut != 0 && e.shortcut == key - b'0')
                    .map_or(panel::HOME, |e| e.page),
            );
        } else {
            if self.entry.editor().digits == 0 {
                self.select(panel::INPUT);
            }
            if self.digits.len() < panel::CAPACITY {
                self.digits.push(key as char);
            } else {
                self.error = true;
            }
        }
        None
    }

    fn enter(&mut self) {
        if self.digits.is_empty() {
            if let Some(value) = self.reference(self.entry) {
                *value = None;
            }
            self.select(panel::HOME);
            return;
        }
        let Some(v) = self.entry.editor().parse(&self.digits) else {
            self.error = true;
            return;
        };
        match self.entry {
            Entry::Com1 | Entry::Com2 => self.radios[usize::from(self.entry == Entry::Com2)] = v,
            Entry::Code => self.code = v,
            page => {
                if let Some(value) = self.reference(page) {
                    *value = Some(v);
                }
            }
        }
        self.digits.clear();
    }
}

impl Screen {
    fn show(&mut self, page: Page) {
        self.powered = true;
        self.test = false;
        self.page = page;
    }

    fn toggle(&mut self, a: Page, b: Page) {
        self.show(if self.showing(a) { b } else { a });
    }

    fn next(&mut self, armed: bool) {
        let current = PAGES
            .iter()
            .position(|e| e.0 == self.page)
            .expect("validated display page");
        if let Some(&(page, ..)) = PAGES
            .iter()
            .cycle()
            .skip(current + 1)
            .take(PAGES.len())
            .find(|e| !e.1 || armed)
        {
            self.show(page);
        }
    }

    pub(super) fn label(&self, slot: usize) -> (&'static str, bool) {
        let active = PAGES.iter().any(|e| e.0 == self.page && e.2 == slot);
        if let Some(key) = panel::key(self.page, slot) {
            return (key.0, active);
        }
        let Some(key) = panel::button(slot) else {
            return ("", false);
        };
        let alternate = match key.action {
            Action::TogglePage(page, _) => self.page == page,
            Action::Metric => self.metric,
            Action::TrackUp(_) => self.track_up,
            _ => false,
        };
        (
            if alternate {
                key.alternate
            } else {
                key.caption
            },
            active,
        )
    }
}
