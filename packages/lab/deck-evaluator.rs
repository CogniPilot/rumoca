//! Browser adapter for the same aircraft panel used by rumoca-lab-bevy.
use std::cell::RefCell;
#[path = "../../crates/rumoca-lab/src/deck/mod.rs"]
#[allow(dead_code)]
mod deck;
#[path = "../../crates/rumoca-lab/src/traffic/effects/mod.rs"]
mod effects;
#[path = "../../crates/rumoca-lab/src/chart/layers.rs"]
#[allow(dead_code, unused_imports)]
mod layers;

thread_local! {
    static BREAKUP:RefCell<[f32;14]>=const { RefCell::new([0.;14]) };
    static WAKE:RefCell<[f32;9]>=const { RefCell::new([0.;9]) };
    static IMPACT:RefCell<[f32;6]>=const { RefCell::new([0.;6]) };
    static TRAILS: RefCell<effects::trails::Trails> = RefCell::default();
    static BURST: RefCell<Vec<effects::trails::Billboard>> = RefCell::default();
}

#[unsafe(no_mangle)]
pub extern "C" fn breakup_view(
    age: f64,
    piece: f64,
    east: f64,
    north: f64,
    up: f64,
    clearance: f64,
    seed: f64,
) -> *const f32 {
    BREAKUP.with_borrow_mut(|result| {
        *result = effects::breakup_view([age, piece, east, north, up, clearance, seed]);
        result.as_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn wake_sample(
    time: f64,
    motor: f64,
    fraction: f64,
    seed: f64,
    level: f64,
    speed: f64,
) -> *const f32 {
    WAKE.with_borrow_mut(|result| {
        *result = effects::wake_sample(time, [motor, fraction, seed, level, speed]);
        result.as_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn impact_view(
    time: f64,
    age: f64,
    strength: f64,
    side: f64,
    health: f64,
    integrity: f64,
) -> *const f32 {
    IMPACT.with_borrow_mut(|result| {
        *result = effects::impact_view(time, [age, strength, side, health, integrity]);
        result.as_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn draw_stream(
    index: usize,
    age: f64,
    id: f64,
    x: f64,
    y: f64,
    z: f64,
    vx: f64,
    vy: f64,
    vz: f64,
) -> usize {
    let Some(stream) = deck::PARTICLE_STREAMS.get(index) else {
        return 0;
    };
    BURST.with_borrow_mut(|rows| {
        effects::event_rows(rows, stream, age, id, [x, y, z], [vx, vy, vz]);
        rows.len()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn stream_rows() -> *const f32 {
    BURST.with_borrow(|rows| rows.as_flattened().as_ptr())
}

#[unsafe(no_mangle)]
pub extern "C" fn clear_trails() {
    TRAILS.with_borrow_mut(|trails| *trails = Default::default());
}

#[unsafe(no_mangle)]
pub extern "C" fn trail_point(
    id: u32,
    kind: u8,
    time: f64,
    x: f64,
    y: f64,
    z: f64,
    strength: f64,
    age: f64,
    seed: f64,
    east: f64,
    north: f64,
    up: f64,
) {
    use effects::trails::Deposit;
    let point = Deposit {
        time,
        position: [x, y, z],
        strength,
        kind,
    };
    let launch = (age >= 0.).then_some((
        Deposit {
            time: time - age,
            position: [east, up, -north],
            ..point
        },
        seed,
    ));
    TRAILS.with_borrow_mut(|trails| trails.emit(id, point, launch));
}

#[unsafe(no_mangle)]
pub extern "C" fn draw_trails(time: f64, capacity: usize) -> usize {
    TRAILS.with_borrow_mut(|trails| trails.draw(time, capacity).len())
}

#[unsafe(no_mangle)]
pub extern "C" fn trail_rows() -> *const f32 {
    TRAILS.with_borrow(|trails| trails.rows().as_flattened().as_ptr())
}

use deck::{Deck, DisplayCache, Image, KEYS, LAMPS, Light, SURFACES};

// Retain the original settings prefix. Each surface adds its paint and
// camera flags, chart radius (zero when absent), and rotation in radians.
const SETTINGS: usize = 18;
const LAYER: usize = 4;

struct Panel {
    controls: Deck,
    images: [Image; 6],
    lists: [Image; 6],
    chart: Image,
    chart_pixels: Option<Image>,
    lights: [Light; KEYS + LAMPS],
    settings: [f32; SETTINGS + LAYER * SURFACES.len()],
    displays: DisplayCache,
    cassette: [f32; 8],
}
thread_local! {
    static PANEL:RefCell<Panel>=RefCell::new(Panel{
        controls:Deck::default(),
        images:SURFACES.map(|s|Image::new(s.size())),
        chart:Image::display_list(SURFACES[1].size()),
        chart_pixels:None,
        lists:SURFACES.map(|s|Image::display_list(s.size())),
        lights:[Light::default();KEYS+LAMPS],
        settings:[0.;SETTINGS + LAYER * SURFACES.len()],
        displays:DisplayCache::default(),
        cassette:[0.;8]
    });
}

// SAFETY: The browser reads a bounds-checked Uint8Array in Wasm linear memory.
// It decodes the name synchronously and caches only the string.
#[link(wasm_import_module = "session")]
unsafe extern "C" {
    safe fn instrument(offset: usize, length: usize) -> f32;
}
fn reading(name: &str) -> Option<f32> {
    let value = instrument(name.as_ptr().addr(), name.len());
    value.is_finite().then_some(value)
}

fn read(name: &str) -> f32 {
    reading(name).unwrap_or_default()
}

#[unsafe(no_mangle)]
pub extern "C" fn channel(receiver: usize) -> u32 {
    PANEL.with_borrow(|p| p.controls.channel(receiver).unwrap_or(0))
}

#[unsafe(no_mangle)]
pub extern "C" fn activate(key: usize) -> *const u8 {
    PANEL.with_borrow_mut(|p| {
        let code = p.controls.activate(key).unwrap_or("");
        LAST.with_borrow_mut(|last| *last = code.len());
        code.as_ptr()
    })
}

thread_local! {static LAST:RefCell<usize>=const{RefCell::new(0)};}

#[unsafe(no_mangle)]
pub extern "C" fn key_size() -> usize {
    LAST.with_borrow(|v| *v)
}

#[unsafe(no_mangle)]
pub extern "C" fn hold(key: usize) -> *const u8 {
    PANEL.with_borrow(|p| {
        let code = p.controls.hold(key).unwrap_or("");
        LAST.with_borrow_mut(|last| *last = code.len());
        code.as_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn legend(key: usize) -> *const u8 {
    PANEL.with_borrow(|p| p.controls.hint(key).as_ptr())
}
#[unsafe(no_mangle)]
pub extern "C" fn legend_size(key: usize) -> usize {
    PANEL.with_borrow(|p| p.controls.hint(key).len())
}

#[unsafe(no_mangle)]
pub extern "C" fn console_key(side: usize, v: f32) -> usize {
    [deck::Surface::ConsoleLeft, deck::Surface::ConsoleRight]
        .get(side)
        .and_then(|surface| surface.console_key(v))
        .unwrap_or_default()
}

#[unsafe(no_mangle)]
pub extern "C" fn chart_distance(east: f32, north: f32) -> f32 {
    deck::chart_distance([east, north])
}

#[unsafe(no_mangle)]
pub extern "C" fn settings(hover: usize, pressed: usize, distance: f32) -> *const f32 {
    compose(hover, pressed, distance, true, true)
}

#[unsafe(no_mangle)]
pub extern "C" fn compose(
    hover: usize,
    pressed: usize,
    distance: f32,
    all: bool,
    changed: bool,
) -> *const f32 {
    PANEL.with_borrow_mut(|p| {
        let d = &mut p.controls;
        d.hover = hover;
        d.pressed = pressed;
        d.update(&read);
        for (i, light) in p.lights.iter_mut().enumerate() {
            *light = d.light(i + 1, &read);
        }
        let layers: [deck::DisplayLayer; SURFACES.len()] =
            p.displays.compose(d, &read, all, changed);
        let s = &mut p.settings;
        for (i, layer) in layers.iter().enumerate() {
            s[i] = layer.brightness;
            let offset = SETTINGS + LAYER * i;
            let row = &mut s[offset..offset + LAYER];
            row.copy_from_slice(&[layer.paint.into(), layer.video.into(), 0., 0.]);
            let Some(side) = SURFACES[i].side() else {
                continue;
            };
            let screen = d.screens[side];
            let view = screen.chart_view(distance, &read);
            if layer.chart {
                row[2] = view.radius;
                row[3] = view.rotation;
            }
            let j = 6 + 3 * side;
            s[j] = if layer.live {
                screen.page as usize as f32
            } else {
                -1.
            };
            s[j + 1] = view.radius;
            s[j + 2] = view.rotation;
        }
        s[12] = d.gain;
        s[13] = d.contrast;
        s[14..16].copy_from_slice(&d.light_levels());
        s[16] = d.dimmer;
        s[17] = f32::from(d.test);
        s.as_ptr()
    })
}
#[unsafe(no_mangle)]
pub extern "C" fn transport(
    seconds: f64,
    duration: f64,
    playing: f64,
    action: f64,
    age: f64,
    pressed: f64,
) -> *const f32 {
    PANEL.with_borrow_mut(|p| {
        p.cassette = deck::cassette_pose([seconds, duration, playing, action, age, pressed]);
        p.cassette.as_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn lighting() -> *const Light {
    PANEL.with_borrow(|p| p.lights.as_ptr())
}

#[unsafe(no_mangle)]
pub extern "C" fn draw(i: usize, distance: f32) -> *const u8 {
    PANEL.with_borrow_mut(|p| {
        let Some(&surface) = SURFACES.get(i) else {
            return std::ptr::null();
        };
        let img = &mut p.images[i];
        p.controls.render(surface, img, &read, distance);
        img.rgba.as_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn layer_name(i: usize) -> *const u8 {
    layers::LAYERS
        .get(i)
        .map_or(std::ptr::null(), |layer| layer.world.as_ptr())
}

#[unsafe(no_mangle)]
pub extern "C" fn layer_size(i: usize) -> usize {
    layers::LAYERS.get(i).map_or(0, |layer| layer.world.len())
}

#[unsafe(no_mangle)]
pub extern "C" fn draw_chart(
    i: usize,
    east: f32,
    north: f32,
    range: f32,
    heading: f32,
    pixels: bool,
) -> *const u8 {
    PANEL.with_borrow_mut(|p| {
        let image = if pixels {
            p.chart_pixels
                .get_or_insert_with(|| Image::new(SURFACES[1].size()))
        } else {
            &mut p.chart
        };
        image.clear([0; 4]);
        if let Some(layer) = layers::LAYERS.get(i) {
            layer.annotate(image, [east, north], range, heading);
        }
        if pixels {
            image.rgba.as_ptr()
        } else {
            image.display_bytes().0
        }
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn chart_bytes() -> usize {
    PANEL.with_borrow(|p| p.chart.display_bytes().1)
}

#[unsafe(no_mangle)]
pub extern "C" fn draw_list(i: usize, distance: f32) -> *const u8 {
    PANEL.with_borrow_mut(|p| {
        let Some(&surface) = SURFACES.get(i) else {
            return std::ptr::null();
        };
        let list = &mut p.lists[i];
        p.controls.render(surface, list, &read, distance);
        list.display_bytes().0
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn list_bytes(i: usize) -> usize {
    PANEL.with_borrow(|p| p.lists.get(i).map_or(0, |list| list.display_bytes().1))
}

use deck::helmet::{ALTITUDE, CAPACITY, Contact, Overlay, SPEED, Symbol, View};

#[derive(Default)]
struct Visor {
    layout: Overlay,
    image: Option<(bool, deck::Image)>,
    bytes: usize,
}

thread_local! {
    static VISOR: RefCell<Visor> = RefCell::new(Visor::default());
    static CONTACTS: RefCell<[[f32; 5]; CAPACITY]> = const { RefCell::new([[0.; 5]; CAPACITY]) };
}

/// Projected x, y, w, range in metres and marker state for each visible game contact.
#[unsafe(no_mangle)]
pub extern "C" fn visor_contacts() -> *mut f32 {
    CONTACTS.with_borrow_mut(|rows| rows.as_flattened_mut().as_mut_ptr())
}

#[unsafe(no_mangle)]
pub extern "C" fn visor_draw(
    width: f32,
    height: f32,
    right: f32,
    top: f32,
    heading: f32,
    offset: f32,
    cells: usize,
    w: usize,
    h: usize,
    sx: f32,
    sy: f32,
    gpu: bool,
) -> *const u8 {
    let view = View {
        size: [width, height],
        dock: (right > 0.).then_some([right, top]),
        heading_deg: heading,
        look_deg: offset,
        flight: reading(SPEED).zip(reading(ALTITUDE)).map(|(s, a)| [s, a]),
    };
    let points = CONTACTS.with_borrow(|data| {
        data.map(|[x, y, w, distance_m, state]| Contact {
            clip: [x, y, w],
            distance_m,
            symbol: Symbol::from_code(state as u8),
        })
    });
    VISOR.with_borrow_mut(|visor| {
        visor
            .layout
            .update(view, &points[..(cells / 5).min(CAPACITY)]);
        visor.bytes = 0;
        if visor.layout.strokes.is_empty() {
            return std::ptr::null();
        }
        let size = [w, h];
        if visor
            .image
            .as_ref()
            .is_none_or(|(list, image)| *list != gpu || image.size() != size)
        {
            let image = if gpu {
                deck::Image::display_list(size)
            } else {
                deck::Image::new(size)
            };
            visor.image = Some((gpu, image));
        }
        let (_, image) = visor.image.as_mut().unwrap();
        image.clear([0; 4]);
        visor.layout.paint_scaled(image, [sx, sy]);
        let data = if gpu {
            image.display_data()
        } else {
            &image.rgba
        };
        visor.bytes = data.len();
        data.as_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn visor_size() -> usize {
    VISOR.with_borrow(|visor| visor.bytes)
}
