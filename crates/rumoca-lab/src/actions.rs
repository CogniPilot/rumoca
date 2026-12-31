//! Shared commands, menu hierarchy and shortcuts from Rumoca.GUI.Default.
mod generated {
    use super::{
        Choice, GraphicsChoice, InspectionLayer, Palette, Pattern, PhaseStyle, Role, SessionLayout,
        SessionLegend, SkyChoice, TimeRange, TimelineStyle, WaveInk, WaveLegend, WaveView,
        WeatherProfile, Widget,
    };

    include!(concat!(
        env!("OUT_DIR"),
        "/crates/rumoca-lab/src/actions/generated.rs"
    ));
}
use generated::WIDGETS;
pub use generated::{
    FIDELITY_ORDER, Id, LAYOUT, LEGEND, LOADING, LOADING_RIG, PALETTES, PHASES, PREPARING_FRAME,
    Phase, RANGES, STARTUP_SECONDS, TIMELINE, WAVE_KEY, graphics_choice, inspection_layer,
    pad_label, service_available, sky_choice, wave_view, weather_profile,
};

/// RGB values from the same Modelica color records as the browser and dialog.
pub struct Palette {
    pub value: &'static str,
    pub canvas: u32,
    pub panel: u32,
    pub field: u32,
    pub line: u32,
    pub text: u32,
    pub muted: u32,
    pub accent: u32,
    pub on_accent: u32,
    pub highlight: u32,
}

/// Lighting preset and time dependencies of a Time of day selection.
#[derive(Clone, Copy, Debug)]
pub struct SkyChoice {
    pub preset: u8,
    pub animated: bool,
    pub needs_observer: bool,
}

/// Native draw resources for a graphics preset.
pub struct GraphicsChoice {
    pub shadow: usize,
    pub multisample: bool,
}

/// A choice on the Conditions menu, in the units of the weather model.
pub struct WeatherProfile {
    pub low: f64,
    pub middle: f64,
    pub high: f64,
    pub rain: f64,
    pub hail: f64,
    pub snow: f64,
    pub visibility: f64,
}

pub struct SessionLegend {
    pub orbit_hint: &'static str,
    pub controller_hint: &'static str,
    pub move_hint: &'static str,
    pub walk_hint: &'static str,
    pub wait_hint: &'static str,
    pub restart_hint: &'static str,
    pub period_ms: u32,
    pub control_notices: [&'static str; 6],
    pub on_label: &'static str,
    pub off_label: &'static str,
    pub unavailable: &'static str,
    pub reset_trim: &'static str,
    pub control_precision: usize,
    pub precision: usize,
    pub heading: &'static str,
    pub location_separator: &'static str,
    pub unit: &'static str,
    pub coordinates: [&'static str; 3],
    pub directions: [&'static str; 8],
    pub duel_camera: &'static str,
    pub cameras: [&'static str; 3],
    pub buttons: [&'static str; 14],
    pub overrides: [&'static str; 14],
    pub vertical: [&'static str; 2],
}

pub struct SessionLayout {
    pub heading_width: f32,
    pub heading_title_size: f32,
    pub heading_text_size: f32,
    pub heading_gap: f32,
    pub dock_width: f32,
    pub margin: f32,
    pub dock_height: f32,
    pub panel_inset: f32,
    pub tab_height: f32,
    pub tab_gap: f32,
    pub compact_controls_height: f32,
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
    pub sample_ms: u32,
    pub retention_ms: u32,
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
    pub new_states: &'static str,
    pub fps: &'static str,
    pub pace: &'static str,
    pub target: &'static str,
    pub interval: &'static str,
    pub over: &'static str,
    pub misses: &'static str,
}

#[derive(Clone, Copy)]
pub struct WaveInk {
    pub label: &'static str,
    pub rgba: [u8; 4],
}

pub struct WaveLegend {
    pub heading: &'static str,
    pub unit: &'static str,
    pub surface: WaveInk,
    pub wind: WaveInk,
    pub swell: WaveInk,
    pub near: WaveInk,
    pub trough: WaveInk,
    pub crest: WaveInk,
    pub sink: WaveInk,
    pub source: WaveInk,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct WaveView {
    pub samples: bool,
    pub wind: bool,
    pub swell: bool,
    pub near: bool,
    pub contours: bool,
}

impl WaveView {
    pub fn available(self, samples: bool, wake: bool) -> Self {
        self.scope(samples, wake).unwrap_or_default()
    }

    /// None requests the combined surface, with no individual component passes.
    pub fn scope(self, samples: bool, wake: bool) -> Option<Self> {
        let read = wave_scope::project([
            ("showSamples", f64::from(self.samples)),
            ("showWind", f64::from(self.wind)),
            ("showSwell", f64::from(self.swell)),
            ("showNear", f64::from(self.near)),
            ("showContours", f64::from(self.contours)),
            ("hasHulls", f64::from(samples)),
            ("hasWake", f64::from(wake)),
        ]);
        (read("surface") == 0.).then(|| Self {
            samples: read("samples") > 0.,
            wind: read("wind") > 0.,
            swell: read("swell") > 0.,
            near: read("near") > 0.,
            contours: read("contours") > 0.,
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct InspectionLayer {
    pub toggle: Id,
    pub sample_mode: &'static str,
}

pub struct InspectionMode {
    pub physics: bool,
    pub layer: bool,
    pub request_samples: bool,
    pub visible: bool,
}

impl InspectionLayer {
    pub fn display(
        self,
        selecting: bool,
        physics: bool,
        enabled: bool,
        samples: bool,
    ) -> InspectionMode {
        let read = inspection_mode::project([
            ("selecting", f64::from(selecting)),
            ("physics", f64::from(physics)),
            ("enabled", f64::from(enabled)),
            ("needsSamples", f64::from(!self.sample_mode.is_empty())),
            ("samples", f64::from(samples)),
        ]);
        InspectionMode {
            physics: read("physicsOn") > 0.,
            layer: read("layerOn") > 0.,
            request_samples: read("requestSamples") > 0.,
            visible: read("visible") > 0.,
        }
    }
}

pub struct ChoiceAccess {
    pub offered: bool,
    pub enabled: bool,
}

impl Choice {
    pub fn access(
        &self,
        available: impl Fn(&str) -> bool,
        fallback: Option<&Self>,
    ) -> ChoiceAccess {
        let read = choice_access::project([
            ("needsLayer", f64::from(!self.requires_layer.is_empty())),
            ("connected", f64::from(available(self.requires_layer))),
            ("permits", f64::from(self.enables_dependents)),
            (
                "fallbackPermits",
                f64::from(fallback.is_none_or(|c| c.enables_dependents)),
            ),
        ]);
        ChoiceAccess {
            offered: read("offered") > 0.,
            enabled: read("enabled") > 0.,
        }
    }
}

/// Translate the zero-based host list into the one-based GUI selector.
pub fn next_choice(current: usize, count: usize, skipped: usize) -> Option<usize> {
    let read = choice_advance::project([
        ("current", current as f64 + 1.),
        ("count", count as f64),
        ("skipped", skipped as f64),
    ]);
    (read("nextChoice") as usize).checked_sub(1)
}

pub(crate) fn selector_step(current: f64, count: usize, advance: bool, reverse: bool) -> f64 {
    selector_step::project([
        ("current", current),
        ("count", count as f64),
        ("advance", advance.into()),
        ("reverse", reverse.into()),
    ])("selected")
}

/// Convert a pointer on the stick face to commands and display applied deflection in percent.
pub fn transmitter_stick(
    [x, y]: [f64; 2],
    [left, top, width, height]: [f64; 4],
    positive_left: bool,
    [horizontal, vertical]: [f64; 2],
) -> [f64; 4] {
    let read = transmitter_stick::project([
        ("pointerX", x),
        ("pointerY", y),
        ("left", left),
        ("top", top),
        ("width", width),
        ("height", height),
        ("positiveLeft", positive_left.into()),
        ("horizontal", horizontal),
        ("vertical", vertical),
    ]);
    ["commandX", "commandY", "thumbLeft", "thumbTop"].map(read)
}

/// A move within the same entity can change the set and ordering of available tiers.
pub struct Relaunch {
    pub formation: bool,
    pub fidelity: usize,
}

impl Relaunch {
    pub fn at_spawn<'a>(
        formation: bool,
        seat_available: bool,
        selected: Option<&str>,
        mut tiers: impl Iterator<Item = &'a str>,
    ) -> Self {
        let candidate = selected.and_then(|id| tiers.position(|tier| tier == id));
        let read = relaunch::project([
            ("sameEntity", 1.),
            ("inFormation", formation.into()),
            ("seatAvailable", seat_available.into()),
            ("overrideSelected", selected.is_some().into()),
            ("tierAvailable", candidate.is_some().into()),
        ]);
        Self {
            formation: read("formation") > 0.,
            fidelity: candidate
                .filter(|_| read("carryTier") > 0.)
                .map_or(0, |index| index + 1),
        }
    }
}

pub struct Choice {
    pub enables_dependents: bool,
    pub requires_layer: &'static str,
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
    Output,
    Link,
}

pub struct Widget {
    pub id: Id,
    pub label: &'static str,
    pub icon_path: &'static str,
    pub role: Role,
    pub key: &'static str,
    pub active_label: &'static str,
    pub href: &'static str,
    pub gamepad_hint: &'static str,
    pub requires_service: &'static str,
    pub choice_source: &'static str,
    pub initial_value: &'static str,
    pub unavailable_value: &'static str,
    pub mirrors: Option<Id>,
    pub drawer_key: Option<Id>,
    pub enabled_by: Option<Id>,
    pub dismiss_drawer: bool,
    pub reveal_header: bool,
    pub remember_toggle: bool,
    pub shortcut: &'static str,
    pub pinned: bool,
    pub choices: &'static [Choice],
    section: Id,
    row: usize,
}

macro_rules! session_projection {
    ($name:ident) => {
        #[allow(dead_code, non_snake_case, unused_variables)]
        mod $name {
            include!(concat!(
                env!("OUT_DIR"),
                "/crates/rumoca-lab/src/actions/generated/",
                stringify!($name),
                ".rs"
            ));

            pub(super) fn project(inputs: [(&str, f64); P_LEN]) -> impl Fn(&str) -> f64 {
                let mut p = DEFAULT_P;
                for (name, value) in inputs {
                    p[p_slot(name).unwrap()] = value;
                }
                let mut y = [0.; Y_LEN];
                refresh_algebraics(0., &mut y, &p).expect(stringify!($name));
                move |name| y[y_slot(name).unwrap()]
            }
        }
    };
}
session_projection!(control_face);
session_projection!(effects_level);
session_projection!(scene_surface);
session_projection!(choice_change);
session_projection!(drawer_transition);
session_projection!(switch_display);
session_projection!(choice_access);
session_projection!(choice_advance);
session_projection!(selector_step);
session_projection!(transmitter_stick);
session_projection!(relaunch);
session_projection!(wave_scope);
session_projection!(inspection_mode);

pub(crate) struct ControlFace {
    pub reverse_keys: bool,
    pub endpoints: [usize; 2],
}

impl ControlFace {
    pub(crate) fn new(axis: bool, lever: bool, positive_left: bool) -> Self {
        let read = control_face::project([
            ("axis", f64::from(axis)),
            ("lever", f64::from(lever)),
            ("positiveLeft", f64::from(positive_left)),
            ("precision", LEGEND.control_precision as f64),
        ]);
        Self {
            reverse_keys: read("reverseKeys") > 0.,
            endpoints: [read("leftEnd") as usize, read("rightEnd") as usize],
        }
    }
}

pub struct EffectsLevel {
    pub listening: bool,
    pub gain: f32,
    pub playing: bool,
}

pub fn effects_level(live: bool, foreground: bool, enabled: bool, volume: f64) -> EffectsLevel {
    let read = effects_level::project([
        ("live", f64::from(live)),
        ("foreground", f64::from(foreground)),
        ("enabled", f64::from(enabled)),
        ("volume", volume),
    ]);
    EffectsLevel {
        listening: read("listening") > 0.,
        gain: read("gain") as f32,
        playing: read("playing") > 0.,
    }
}

pub struct SceneSurface {
    pub open_water: bool,
    pub level: Option<f32>,
    pub grid: bool,
}

pub fn scene_surface(ground: &str, height: Option<f32>) -> SceneSurface {
    let ocean = ground == "water";
    let height = height.filter(|n| n.is_finite());
    let read = scene_surface::project([
        ("ocean", f64::from(ocean)),
        ("hasDatum", f64::from(height.is_some())),
        ("datum", f64::from(height.unwrap_or_default())),
        ("grid", f64::from(ground == "grid")),
    ]);
    SceneSurface {
        open_water: ocean,
        level: (read("water") > 0.).then(|| read("level") as f32),
        grid: read("showGrid") > 0.,
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct DrawerState {
    pub section: Option<Id>,
    pub folded: bool,
    pub hidden: bool,
}

impl DrawerState {
    /// Bind the host's page mapping to the one-based Session.DrawerTransition indices.
    pub fn transition(self, id: Id, opens_page: bool) -> Self {
        let index = |page: Option<Id>| page.map_or(0., |id| (id as usize + 1) as f64);
        let read = drawer_transition::project([
            ("current", index(self.section)),
            ("target", index(opens_page.then_some(id))),
            ("parentPage", index(self.section.and_then(Id::parent))),
            ("back", f64::from(id == Id::Back)),
            ("dismiss", f64::from(id.widget().dismiss_drawer)),
            ("toggleDock", f64::from(id == Id::DockToggle)),
            ("toggleVisibility", f64::from(id == Id::UiVisibility)),
            ("folded", f64::from(self.folded)),
            ("hidden", f64::from(self.hidden)),
        ]);
        let slot = read("page") as usize;
        Self {
            section: slot.checked_sub(1).map(|i| WIDGETS[i].id),
            folded: read("dockClosed") > 0.,
            hidden: read("concealed") > 0.,
        }
    }
}

pub struct SwitchDisplay {
    pub checked: bool,
    pub pinned: bool,
    pub visible_pin: bool,
    pub active_label: Option<&'static str>,
    pub expand_header: bool,
}

pub struct ChoiceChange {
    pub selected: Option<&'static Choice>,
    pub replacement: Option<&'static Choice>,
    pub fallback: Option<&'static Choice>,
}

impl Widget {
    pub fn display(
        &self,
        active: bool,
        available: bool,
        checked: Option<bool>,
        pin: Option<bool>,
    ) -> SwitchDisplay {
        let read = switch_display::project([
            ("initialChecked", f64::from(self.initial_value == "true")),
            ("remember", f64::from(self.remember_toggle)),
            ("initialPin", f64::from(self.pinned)),
            ("savedChecked", checked.map_or(-1., f64::from)),
            ("savedPin", pin.map_or(-1., f64::from)),
            ("active", f64::from(active)),
            ("available", f64::from(available)),
            ("hasShortcut", f64::from(!self.shortcut.is_empty())),
            ("hasActiveLabel", f64::from(!self.active_label.is_empty())),
            ("revealHeader", f64::from(self.reveal_header)),
        ]);
        SwitchDisplay {
            checked: read("checked") > 0.,
            pinned: read("pinned") > 0.,
            visible_pin: read("visiblePin") > 0.,
            active_label: (read("useActiveLabel") > 0.).then_some(self.active_label),
            expand_header: read("expandHeader") > 0.,
        }
    }

    /// Zero-based menu position of a persisted choice; the first choice for an unknown value.
    pub fn choice_index(&self, value: &str) -> usize {
        self.choices
            .iter()
            .position(|c| c.value == value)
            .unwrap_or_default()
    }

    /// Convert persisted strings to the one-based menu indices used by Session.ChoiceChange.
    pub fn resolve_choice(
        &self,
        saved: Option<&str>,
        edit: Option<&str>,
        peer: Option<(&str, &str)>,
    ) -> ChoiceChange {
        let index = |value| {
            self.choices
                .iter()
                .position(|c| Some(c.value) == value)
                .map_or(0., |i| (i + 1) as f64)
        };
        let output = choice_change::project([
            ("saved", index(saved)),
            ("requested", index(edit)),
            ("initialChoice", index(Some(self.initial_value))),
            ("launchAllowed", 0.),
            ("editing", f64::from(edit.is_some())),
            ("peer", index(peer.map(|(current, _)| current))),
            ("peerInitial", index(peer.map(|(_, initial)| initial))),
            ("unavailableChoice", index(Some(self.unavailable_value))),
        ]);
        let read = |name| {
            let slot = output(name) as usize;
            self.choices.get(slot.checked_sub(1)?)
        };
        ChoiceChange {
            selected: read("selected"),
            replacement: read("replacement"),
            fallback: read("fallback"),
        }
    }
}

impl Id {
    pub fn action(self) -> Self {
        WIDGETS
            .get(self as usize)
            .and_then(|w| w.mirrors)
            .unwrap_or(self)
    }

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

    pub fn keyboard() -> impl Iterator<Item = Id> {
        WIDGETS
            .iter()
            .filter_map(|w| (!w.key.is_empty()).then_some(w.id))
    }

    pub fn key_binding(key: &str) -> Option<Self> {
        WIDGETS
            .iter()
            .find_map(|w| (!key.is_empty() && w.key == key).then_some(w.id))
    }

    pub fn caption(self, active: bool) -> String {
        let w = self.widget();
        let mut label = w
            .display(active, true, None, None)
            .active_label
            .unwrap_or(w.label)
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
    fn sliders_keep_their_key_and_endpoint_order() {
        let port = ControlFace::new(true, false, true);
        assert!(!port.reverse_keys);
        assert_eq!(port.endpoints, [1, 0]);
        let lever = ControlFace::new(false, true, false);
        assert!(lever.reverse_keys);
        assert_eq!(lever.endpoints, [0, 1]);
        assert!(!ControlFace::new(false, false, false).reverse_keys);
    }

    #[test]
    fn surface_and_audio_follow_the_connected_session() {
        let basin = scene_surface("grid", Some(-2.5));
        assert!(!basin.open_water && !basin.grid);
        assert_eq!(basin.level, Some(-2.5));
        assert_eq!(scene_surface("water", None).level, Some(0.));
        assert!(scene_surface("grid", None).grid);
        assert_eq!(effects_level(true, true, true, 75.).gain, 0.75);
        let quiet = effects_level(true, true, false, 100.);
        assert!(quiet.listening && !quiet.playing);
        assert!(!effects_level(false, true, true, 50.).listening);
        assert!(!effects_level(true, false, true, 50.).playing);
    }

    #[test]
    fn nested_drawer_keys_and_visibility_release_the_page() {
        let root = DrawerState::default();
        let settings = root.transition(Id::Settings, true);
        let graphics = settings.transition(Id::Graphics, true);
        let back = Id::MainMenu.widget().drawer_key.unwrap();
        assert_eq!(back, Id::Back);
        assert_eq!(graphics.transition(back, false), settings);
        assert_eq!(settings.transition(back, false), root);
        assert_eq!(graphics.transition(Id::Close, false), root);
        assert_eq!(graphics.transition(Id::Graphics, true), root);
        assert_eq!(graphics.transition(Id::Quality, false), graphics);
        let hidden = graphics.transition(Id::UiVisibility, false);
        assert!(hidden.hidden && hidden.folded && hidden.section.is_none());
        let folded = hidden.transition(Id::UiVisibility, false);
        assert_eq!(folded, graphics.transition(Id::DockToggle, false));
        assert_eq!(folded.transition(Id::DockToggle, false), root);
        assert_eq!(hidden.transition(Id::Settings, true), settings);
    }

    #[test]
    fn switch_restore_and_pin_visibility_are_independent() {
        let telemetry = |available| {
            Id::Telemetry
                .widget()
                .display(true, available, Some(true), None)
        };
        assert!(!telemetry(false).checked);
        assert!(telemetry(true).checked && telemetry(true).expand_header);
        let map = |available| Id::Map.widget().display(false, available, None, Some(true));
        assert!(map(false).pinned && !map(false).visible_pin);
        assert!(map(true).visible_pin);
        assert!(
            Id::BodyAxes
                .widget()
                .display(false, true, Some(false), None)
                .checked
        );
        assert_eq!(
            Id::Pause
                .widget()
                .display(true, true, None, None)
                .active_label,
            Some("Resume")
        );
    }

    #[test]
    fn every_graphics_choice_has_a_native_draw_budget() {
        let widget = Id::Quality.widget();
        assert!(graphics_choice(widget.initial_value).is_some());
        for choice in widget.choices {
            let quality = graphics_choice(choice.value).unwrap();
            assert!(quality.shadow == 0 || quality.shadow.is_power_of_two());
        }
        assert!(graphics_choice("unknown").is_none());
    }

    #[test]
    fn session_groups_use_the_active_connections() {
        let offered = |id: Id, services: &[&str]| {
            service_available(id.widget().requires_service, |s| services.contains(&s))
        };
        assert!(offered(Id::Controls, &[]));
        assert!(offered(Id::Pause, &["previewClock"]));
        for id in [Id::Respawn, Id::Speed, Id::CycleCamera, Id::ResetCamera] {
            assert!(!offered(id, &["previewClock"]));
        }
        for id in [Id::Pause, Id::Respawn, Id::Speed] {
            assert!(offered(id, &["session"]));
        }
        for id in [Id::CycleCamera, Id::ResetCamera] {
            assert!(offered(id, &["camera"]));
        }
        for id in [Id::WaterGrid, Id::WaveLayer, Id::Waves] {
            assert!(offered(id, &["openWater", "water"]));
            assert!(!offered(id, &["water"]));
            assert!(!offered(id, &["openWater"]));
        }
        assert!(offered(Id::Radio, &["radio"]));
        assert!(!offered(Id::Audio, &["radio"]));
        for source in ["atc", "teamSpeech", "effects"] {
            assert!(offered(Id::Audio, &[source]));
        }
        assert!(offered(Id::Players, &["traffic"]));
        assert!(offered(Id::Players, &["players"]));
        assert!(!offered(Id::Players, &[]));
        assert_eq!(Id::CycleCamera.widget().gamepad_hint, "D-pad ← / →");
        assert!(Id::keyboard().any(|id| id == Id::Pause));
        assert_eq!(pad_label("PadLeftUp"), Some("LS ↑"));
        assert_eq!(pad_label("Space"), None);
    }

    #[test]
    fn selecting_a_path_uses_its_declared_toggle_and_requested_view() {
        assert_eq!(inspection_layer(""), None);
        assert_eq!(inspection_layer("pose"), None);
        let loads = inspection_layer("showLoads").unwrap();
        assert_eq!(loads.toggle, Id::ShowLoads);
        assert!(loads.sample_mode.is_empty());
        assert!(loads.display(false, true, true, false).visible);
        let hull = inspection_layer("pontoons").unwrap();
        assert_eq!(hull.toggle, Id::WaterGrid);
        assert!(wave_view(hull.sample_mode).samples);
        let selected = hull.display(true, false, false, false);
        assert!(selected.physics && selected.layer && selected.request_samples && selected.visible);
        assert!(!hull.display(true, false, false, true).request_samples);
        assert!(!hull.display(false, true, false, true).visible);
        assert!(!hull.display(false, false, true, true).visible);
        assert!(!hull.display(false, true, true, false).visible);
        assert!(hull.display(false, true, true, true).visible);
        assert!(
            Id::WaveLayer
                .widget()
                .choices
                .iter()
                .any(|choice| choice.value == hull.sample_mode
                    && choice.requires_layer == "pontoons")
        );
    }

    #[test]
    fn wave_choices_filter_each_field_by_its_measurements() {
        let combined = WaveView::default();
        assert_eq!(wave_view("surface"), combined);
        let samples = wave_view("pontoons");
        assert!(samples.samples);
        assert_eq!(wave_view("auto"), samples);
        assert_eq!(samples.available(false, true), combined);
        for id in ["near", "contours"] {
            let view = wave_view(id);
            assert_eq!((view.near, view.contours), (id == "near", id == "contours"));
            assert_eq!(view.available(true, false), combined);
        }
        let all = wave_view("all");
        assert_eq!(
            all.available(false, false),
            WaveView {
                wind: true,
                swell: true,
                ..combined
            }
        );
        assert_eq!(
            all.available(true, true),
            WaveView {
                samples: true,
                wind: true,
                swell: true,
                near: true,
                ..combined
            }
        );
        assert_eq!(WAVE_KEY.unit, "cm");
        assert_ne!(WAVE_KEY.trough.rgba, WAVE_KEY.crest.rgba);
    }

    #[test]
    fn selector_access_and_wrap_follow_the_active_services() {
        assert_eq!(next_choice(0, 0, 0), None);
        assert_eq!(next_choice(0, 1, 0), Some(0));
        assert_eq!(next_choice(2, 3, 0), Some(0));
        assert_eq!(next_choice(1, 3, 2), Some(1));
        let change = Id::SpeechMode
            .widget()
            .resolve_choice(Some("cpu"), None, None);
        let mode = change.selected.unwrap();
        let online = mode.access(|layer| layer == "liveSpeech", change.fallback);
        assert!(online.offered && online.enabled);
        let offline = mode.access(|_| false, change.fallback);
        assert!(!offline.offered && !offline.enabled);
    }

    #[test]
    fn selector_restore_preserves_ownership_and_uses_declared_fallbacks() {
        let own = Id::OwnVoice.widget().initial_value;
        let wing = Id::WingVoice.widget().initial_value;
        let menu = Id::WingVoice.widget();
        let repair = menu.resolve_choice(Some(wing), None, Some((wing, own)));
        assert_eq!(repair.selected.unwrap().value, own);
        assert!(repair.replacement.is_none());
        let swap = menu.resolve_choice(Some(wing), Some(own), Some((own, own)));
        assert_eq!(swap.selected.unwrap().value, own);
        assert_eq!(swap.replacement.unwrap().value, wing);
        assert!(
            menu.resolve_choice(None, Some("removed"), None)
                .selected
                .is_none()
        );
        for (id, value, missing) in [
            (Id::SpeechMode, "cpu", "recorded"),
            (Id::WaveLayer, "pontoons", "surface"),
        ] {
            let change = id.widget().resolve_choice(Some(value), None, None);
            assert_eq!(change.selected.unwrap().value, value);
            assert_eq!(change.fallback.unwrap().value, missing);
        }
    }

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
