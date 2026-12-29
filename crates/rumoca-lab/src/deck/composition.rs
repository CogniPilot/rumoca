//! Shared display state between the deck evaluator and the native cockpit.
use super::{Deck, KEYS, Page, Reader, SURFACES, Surface, instruments, panel};

#[derive(Clone, Copy, Debug)]
pub struct DisplayLayer {
    pub paint: bool,
    pub brightness: f32,
    pub live: bool,
    pub video: bool,
    pub chart: bool,
    pub(super) pattern: bool,
    pub(super) labels: bool,
}

// Keep the selected controls, hover, numeric readouts and illumination that
// determine a console's pixels and material. A skipped panel keeps its cache.
#[derive(PartialEq)]
struct ConsoleState {
    on: [bool; KEYS],
    hover: usize,
    flood: f32,
    dimmer: f32,
    brightness: f32,
}

impl ConsoleState {
    fn read(surface: Surface, deck: &Deck, read: &Reader<'_>) -> Option<Self> {
        let first = surface.console_key(0.)?;
        let last = surface.console_key(1.)?;
        let mut on = [false; KEYS];
        for id in first..=last {
            on[id - 1] = deck.selected(id, read);
        }
        Some(Self {
            on,
            hover: deck.hover,
            flood: deck.flood,
            dimmer: deck.dimmer,
            brightness: deck.screens[0].brightness,
        })
    }
}

#[derive(Default)]
pub struct DisplayCache {
    prior: [Option<ConsoleState>; SURFACES.len()],
}

impl DisplayCache {
    /// Evaluate after a HUD deadline. The other surfaces can have a slower cadence.
    pub fn compose(
        &mut self,
        deck: &Deck,
        read: &Reader<'_>,
        panel_due: bool,
        changed: bool,
    ) -> [DisplayLayer; SURFACES.len()] {
        SURFACES.map(|surface| {
            let mut dirty = changed;
            if panel_due && let Some(values) = ConsoleState::read(surface, deck, read) {
                let previous = &mut self.prior[surface as usize];
                dirty |= previous.as_ref() != Some(&values);
                *previous = Some(values);
            }
            deck.layer(surface, panel_due, dirty)
        })
    }
}

impl Deck {
    pub(super) fn layer(&self, surface: Surface, panel_due: bool, changed: bool) -> DisplayLayer {
        let side = surface.side();
        let screen = self.screens[side.unwrap_or_default()];
        let [base, dim_scale, flood_scale] = panel::CONSOLE_BRIGHTNESS;
        let result = instruments::DisplayLayer::Input {
            hud: (surface == Surface::Hud).into(),
            console: matches!(surface, Surface::ConsoleLeft | Surface::ConsoleRight).into(),
            screen: side.is_some().into(),
            panelDue: panel_due.into(),
            changed: changed.into(),
            powered: screen.powered.into(),
            panelTest: self.test.into(),
            screenTest: screen.test.into(),
            cameraPage: (screen.page == Page::Camera).into(),
            chartPage: (screen.page == Page::Map).into(),
            simple: screen.simple.into(),
            gamePage: (screen.page == panel::GAME_PAGE).into(),
            symbol: self.symbol,
            dimmer: self.dimmer,
            flood: self.flood,
            screenLevel: screen.brightness,
            minimum: panel::ADJUST,
            base,
            dimScale: dim_scale,
            floodScale: flood_scale,
        }
        .project();
        DisplayLayer {
            paint: result.paint > 0.,
            brightness: result.brightness,
            live: result.live > 0.,
            video: result.video > 0.,
            chart: result.chart > 0.,
            pattern: result.pattern > 0.,
            labels: result.labels > 0.,
        }
    }
}
