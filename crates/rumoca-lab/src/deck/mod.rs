//! Cockpit controller shared by the native scene and browser instrument textures.
/// Modelica display kernels and their common graphics entry points.
pub const DISPLAY_WGSL: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/crates/rumoca-lab/src/deck/generated/display.wgsl"
));

mod composition;
mod controls;
#[rustfmt::skip]
mod panel {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/deck/generated/f16.rs"));
}
mod displays;
#[cfg(any(feature = "scene", not(target_arch = "wasm32")))]
pub mod projection;
#[cfg(any(feature = "scene", not(target_arch = "wasm32")))]
pub use projection::{display_camera, display_chart, display_frame, display_point};
mod drawing;
pub mod helmet;
mod hud;
pub mod inspection;
pub(crate) mod instruments;
mod readout;
mod traffic;
#[rustfmt::skip]
#[allow(dead_code,unused_variables)]
#[allow(dead_code, non_snake_case)]
mod lighting {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/deck/generated/lighting.rs"));
}

#[rustfmt::skip]
#[allow(dead_code, unused_variables)]
#[allow(dead_code, non_snake_case)]
mod cassette {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/deck/generated/cassette.rs"));
}

/// Supply and take-up angles, five key travels and the status lamp in display order.
pub fn cassette_pose(inputs: [f64; 6]) -> [f32; 8] {
    let mut p = cassette::DEFAULT_P;
    for (key, value) in [
        "playhead", "duration", "running", "lastKey", "keyAge", "pressed",
    ]
    .into_iter()
    .zip(inputs)
    {
        p[cassette::p_slot(key).expect("cassette input")] =
            if value.is_finite() { value } else { 0. };
    }
    let mut y = [0.; cassette::Y_LEN];
    cassette::refresh_algebraics(0., &mut y, &p).expect("CassetteTransport dimensions");
    [
        "supplyAngle",
        "takeUpAngle",
        "previousTravel",
        "playTravel",
        "nextTravel",
        "stopTravel",
        "pauseTravel",
        "indicator",
    ]
    .map(|key| y[cassette::y_slot(key).expect("cassette output")] as f32)
}

pub use composition::{DisplayCache, DisplayLayer};
pub use controls::description;
pub use instruments::PanelPointer::Input as PanelPointer;
pub use instruments::TowerExchange::Input as TowerExchange;
pub const TOWER_RECORDINGS: &str = include_str!(concat!(
    env!("OUT_DIR"),
    "/crates/rumoca-lab/src/deck/generated/tower.json"
));
pub use drawing::Image;
pub use panel::{
    CALLSIGNS, CAMERA, COCKPIT, FLY_MATCH, LAUNCH_MESSAGES, MATCH_MESSAGES, NOTICE_TIME,
    PARTICLE_STREAMS, RADIO_GAIN, RESULTS, SHORTCUTS, SIZE_HINT, STORE_BINDINGS, SYSTEM_NAMES,
    TAPE_INDICATOR, TAPE_SUPPLY, TAPE_TAKE_UP, TAPE_WINDOW, TRACK_COLORS, TRACK_LABEL,
    TRACK_SILHOUETTE, TRACK_SYMBOL, TRANSPORT_KEYS, VIEWER_MESSAGES, WATCH_MATCH, radio_rule,
};
#[cfg(feature = "scene")]
pub(crate) use panel::{
    CLEARANCE, COMPASS, GUIDANCE, HEIGHTSTRIP, MACHNUMBER, PITCHLADDER, SPEEDSTRIP, VELOCITY,
};
pub(crate) use panel::{
    CONTACTS, EQUIPMENT, POLICY_ACTIONS, POLICY_CONTROLLER, POLICY_FEATURES, TRAILS,
};

#[derive(Clone, Copy)]
pub struct ParticleStream {
    pub event: &'static str,
    pub also: &'static str,
    pub kind: u8,
    pub count: usize,
    pub ember: bool,
    pub intensity: f64,
    pub seed_scale: f64,
}

#[derive(Clone, Copy)]
pub struct RadioRule {
    pub gate: &'static str,
    pub per_seat: bool,
    pub final_report: bool,
    pub chance: f64,
    pub priority: u8,
    pub life: f64,
    pub cooldown: f64,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
#[repr(usize)]
pub enum Surface {
    Hud,
    Left,
    Right,
    Data,
    ConsoleLeft,
    ConsoleRight,
}
pub const SURFACES: [Surface; 6] = [
    Surface::Hud,
    Surface::Left,
    Surface::Right,
    Surface::Data,
    Surface::ConsoleLeft,
    Surface::ConsoleRight,
];
pub const KEYS: usize = panel::KEYS;
pub const LAMPS: usize = panel::LAMPS;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Face {
    Cap(usize),
    Legend(usize),
    Lens(usize),
}

impl Face {
    pub fn named(name: &str) -> Option<Self> {
        let (prefix, suffix) = name.split_at_checked(name.len().checked_sub(panel::KEY_DIGITS)?)?;
        if !suffix.bytes().all(|b| b.is_ascii_digit()) {
            return None;
        }
        let id = suffix.parse::<usize>().ok()?;
        match prefix {
            panel::KEY_PREFIX => panel_slot(id, false, false).map(Self::Cap),
            panel::LEGEND_PREFIX => panel_slot(id, false, false).map(Self::Legend),
            panel::LAMP_PREFIX => panel_slot(id, true, false).map(Self::Lens),
            _ => None,
        }
    }

    pub fn slot(self) -> usize {
        match self {
            Self::Cap(n) | Self::Legend(n) | Self::Lens(n) => n,
        }
    }

    pub fn travel(self, distance: f32) -> [f32; 3] {
        key_axis(self.slot(), matches!(self, Self::Legend(_)), false).map(|v| v * distance)
    }
}

fn panel_slot(number: usize, lens: bool, transport: bool) -> Option<usize> {
    let slot = instruments::PanelAddress::Input {
        number: number as f32,
        keys: KEYS as f32,
        lamps: LAMPS as f32,
        transports: TRANSPORT_KEYS.len() as f32,
        lens: f32::from(lens),
        transport: f32::from(transport),
    }
    .project()
    .slot as usize;
    (slot != 0).then_some(slot)
}

/// Bus addresses in transport order, resolved once for both picking and drawing.
pub static TRANSPORT_SLOTS: std::sync::LazyLock<[usize; TRANSPORT_KEYS.len()]> =
    std::sync::LazyLock::new(|| {
        std::array::from_fn(|i| panel_slot(i, false, true).expect("registered transport control"))
    });

/// Resolve a released pointer in logical display coordinates.
pub fn panel_gesture(
    pressed: usize,
    hit: usize,
    held: bool,
    start: [f32; 2],
    end: [f32; 2],
) -> Option<usize> {
    let selected = instruments::PanelGesture::Input {
        pressed: pressed as f32,
        hit: hit as f32,
        held: f32::from(held),
        startX: start[0],
        startY: start[1],
        endX: end[0],
        endY: end[1],
        tapRadius: panel::TAP_RADIUS,
    }
    .project()
    .selected as usize;
    (selected != 0).then_some(selected)
}

fn key_axis(slot: usize, legend: bool, transport: bool) -> [f32; 3] {
    let stroke = instruments::KeyTravel::Input {
        slot: slot as f32,
        firstSwitch: *panel::SWITCHES.start() as f32,
        lastSwitch: *panel::SWITCHES.end() as f32,
        legend: f32::from(legend),
        transport: f32::from(transport),
    }
    .project();
    [0., stroke.dy, stroke.dz]
}

/// Local displacement per metre of travel for the transport keys.
pub fn cassette_key_axis() -> [f32; 3] {
    key_axis(TRANSPORT_SLOTS[0], false, true)
}

impl Surface {
    pub fn size(self) -> [usize; 2] {
        panel::SURFACES[self as usize].1
    }
    pub fn name(self) -> &'static str {
        panel::SURFACES[self as usize].0
    }
    pub fn transparent(self) -> bool {
        panel::SURFACES[self as usize].2
    }
    pub fn side(self) -> Option<usize> {
        match self {
            Self::Left => Some(0),
            Self::Right => Some(1),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(usize)]
pub enum Page {
    Camera,
    Flight,
    Map,
    Guidance,
    Fuel,
    Systems,
    Stores,
}
use panel::RANGES;

pub fn chart_distance([east, north]: [f32; 2]) -> f32 {
    instruments::ChartDistance::Input { east, north }
        .project()
        .distance
}

/// Extent in metres and chart rotation in radians for every cockpit renderer.
#[derive(Clone, Copy)]
pub struct ChartView {
    pub radius: f32,
    pub rotation: f32,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Screen {
    pub page: Page,
    pub brightness: f32,
    pub powered: bool,
    pub range: Option<usize>,
    pub track_up: bool,
    pub metric: bool,
    pub simple: bool,
    pub test: bool,
}
impl Screen {
    fn new(side: usize) -> Self {
        Self {
            page: panel::DEFAULT_PAGES[side],
            brightness: 1.,
            powered: true,
            range: None,
            track_up: false,
            metric: false,
            simple: false,
            test: false,
        }
    }
    fn auto_range(distance: f32) -> usize {
        RANGES
            .iter()
            .position(|&(_, limit)| limit > 0. && distance < limit)
            .or_else(|| RANGES.iter().rposition(|&(_, limit)| limit > 0.))
            .unwrap_or_default()
    }
    pub fn chart_range(self, distance: f32) -> f32 {
        RANGES[self.range.unwrap_or_else(|| Self::auto_range(distance))].0
    }
    pub fn chart_view(self, distance: f32, read: &Reader<'_>) -> ChartView {
        let view = instruments::ChartFrame::Input {
            heading: read(panel::ROSE.heading),
            trackUp: self.track_up.into(),
            rangeNm: self.chart_range(distance),
        }
        .project();
        ChartView {
            radius: view.radius,
            rotation: view.rotation,
        }
    }

    pub fn showing(self, page: Page) -> bool {
        self.powered && !self.test && self.page == page
    }
}

use panel::WARNINGS;
const _: () = assert!(WARNINGS.len() <= u16::BITS as usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Entry {
    Status,
    Com1,
    Com2,
    Code,
    List,
    Heading,
    Course,
    Speed,
    Altitude,
    Fuel,
    Trim,
    Tower,
}
#[derive(Debug, Clone)]
pub struct Deck {
    pub screens: [Screen; 2],
    pub dimmer: f32,
    pub flood: f32,
    pub lamp: bool,
    pub simple: bool,
    pub symbol: f32,
    pub gain: f32,
    pub contrast: f32,
    pub hover: usize,
    pub pressed: usize,
    pub test: bool,
    armed: bool,
    previous_events: [f32; WARNINGS.len()],
    acknowledged: u16,
    alerts: u16,
    entry: Entry,
    digits: String,
    error: bool,
    radios: [u32; 2],
    team: usize,
    code: u32,
    heading: Option<u32>,
    course: Option<u32>,
    speed: Option<u32>,
    altitude: Option<u32>,
}
impl Default for Deck {
    fn default() -> Self {
        Self {
            screens: [Screen::new(0), Screen::new(1)],
            dimmer: panel::BACKLIGHT,
            flood: 0.,
            lamp: false,
            simple: false,
            symbol: 1.,
            gain: 1.,
            contrast: 1.,
            hover: 0,
            pressed: 0,
            test: false,
            armed: false,
            previous_events: [0.; WARNINGS.len()],
            acknowledged: 0,
            alerts: 0,
            entry: panel::HOME,
            digits: String::new(),
            error: false,
            radios: [panel::CHANNEL, panel::TEAM_CHANNEL[0]],
            team: 0,
            code: panel::CODE,
            heading: None,
            course: None,
            speed: None,
            altitude: None,
        }
    }
}

pub type Reader<'a> = dyn Fn(&str) -> f32 + 'a;
#[derive(Debug, Default, Copy, Clone)]
#[repr(C)]
pub struct Light {
    pub key: [f32; 3],
    pub ink: [f32; 3],
    pub travel: f32,
}
impl Deck {
    /// Console flood and reading lamp intensities in candela, in display-bus order.
    pub fn light_levels(&self) -> [f32; 2] {
        [
            self.flood * COCKPIT.floodIntensity,
            f32::from(self.lamp) * COCKPIT.lampIntensity,
        ]
    }

    pub fn receiving(&self, team: u8) -> bool {
        team.checked_sub(1)
            .and_then(|n| panel::TEAM_CHANNEL.get(n as usize))
            .is_some_and(|&channel| self.channel(2) == Some(channel))
    }

    pub fn channel(&self, receiver: usize) -> Option<u32> {
        self.radios.get(receiver.checked_sub(1)?).copied()
    }

    pub fn update(&mut self, read: &Reader<'_>) {
        let armed = read(panel::GAME_SIGNAL) > 0.;
        let team = usize::from(read(panel::TEAM_SIGNAL) == 2.);
        if self.team != team {
            self.team = team;
            self.radios[1] = panel::TEAM_CHANNEL[team];
        }
        if self.armed != armed {
            self.armed = armed;
            if armed {
                self.screens[0].page = panel::GAME_PAGE;
            } else {
                for s in &mut self.screens {
                    if s.page == panel::GAME_PAGE {
                        s.page = panel::RETURN_PAGE;
                    }
                }
            }
        }
        self.alerts = 0;
        for (i, &(name, _, retrigger)) in WARNINGS.iter().enumerate() {
            let event = read(name);
            if event > 0. {
                self.alerts |= 1 << i;
            }
            if retrigger && event > 1. && event != self.previous_events[i] {
                self.acknowledged &= !(1 << i);
            }
            self.previous_events[i] = event;
        }
        self.acknowledged &= self.alerts;
    }
    fn alert(&self) -> Option<&'static str> {
        WARNINGS
            .get(self.alerts.trailing_zeros() as usize)
            .map(|a| a.1)
    }
    fn warning(&self, id: usize, read: &Reader<'_>) -> (bool, bool) {
        if id <= KEYS {
            return (false, false);
        }
        let Some(&(_, master, sources)) = panel::LENSES.iter().find(|l| l.0 == id - KEYS - 1)
        else {
            return (false, false);
        };
        let active = (master && self.alerts & !self.acknowledged != 0)
            || sources.iter().any(|s| !s.is_empty() && read(s) > 0.);
        (active, master)
    }
    pub fn light(&self, id: usize, read: &Reader<'_>) -> Light {
        if !(1..=KEYS + LAMPS).contains(&id) {
            return Light::default();
        }
        let yes = |on: bool| if on { 1. } else { 0. };
        let (warning, master) = self.warning(id, read);
        let values = [
            self.dimmer as f64,
            self.flood as f64,
            yes(id == self.pressed),
            yes(self.selected(id, read)),
            yes(id == self.hover),
            yes(warning),
            yes(master),
            yes(self.test),
        ];
        let mut y = [0.; lighting::Y_LEN];
        lighting::refresh_algebraics(0., &mut y, &values).expect("PanelLighting dimensions");
        let value = |key| y[lighting::y_slot(key).expect("PanelLighting output")] as f32;
        Light {
            key: [value("red"), value("green"), value("blue")],
            ink: [value("inkRed"), value("inkGreen"), value("inkBlue")],
            travel: value("travel"),
        }
    }
    pub fn brightness(&self, surface: Surface) -> f32 {
        self.layer(surface, true, true).brightness
    }
    pub fn render(&self, surface: Surface, image: &mut Image, read: &Reader<'_>, distance: f32) {
        debug_assert_eq!(surface.size(), image.size());
        match surface {
            Surface::Hud => self.draw_hud(image, read),
            Surface::Data => self.draw_data(image, read),
            Surface::ConsoleLeft | Surface::ConsoleRight => self.draw_console(surface, image, read),
            _ => self.draw_screen(surface, image, read, distance),
        }
    }
}
