//! Single-threaded, DOM-independent adapter for the Earth observer.
#[path = "../../crates/rumoca-lab/src/earth/mod.rs"]
mod earth;
#[path = "../../crates/rumoca-lab/src/projection.rs"]
mod projection;
use std::cell::RefCell;

thread_local! {
    static WAKE_RANGE: RefCell<[f32;2]> = const {RefCell::new([0.;2])};
    static WAKE_LINES: RefCell<Vec<[f32;7]>> = const {RefCell::new(Vec::new())};
    static SOURCES: RefCell<[f32;earth::WAKE_INPUTS]> = const {RefCell::new([0.;earth::WAKE_INPUTS])};
    static WAKE: RefCell<[[f32;3];earth::WAKE_POINTS]> = const {RefCell::new([[0.;3];earth::WAKE_POINTS])};
    static SEA: RefCell<[f32;earth::WAVE_INPUTS]> = const {RefCell::new([0.;earth::WAVE_INPUTS])};
    static WAVES: RefCell<[[f32;3];earth::WAVE_POINTS]> = const {RefCell::new([[0.;3];earth::WAVE_POINTS])};
    static LAMPS: RefCell<earth::LampGrid> = RefCell::default();
    static PROJECTION: RefCell<[f32;25]> = const {RefCell::new([0.;25])};
    static ROWS: std::cell::Cell<usize> = const {std::cell::Cell::new(0)};
    static INPUTS: RefCell<[f64;15]> = const {RefCell::new([0.;15])};
    static OUTPUTS: RefCell<[f64;53]> = const {RefCell::new([0.;53])};
    static BUFFER: RefCell<Vec<u8>> = const {RefCell::new(Vec::new())};
    static CATALOG: RefCell<Vec<u8>> = const {RefCell::new(Vec::new())};
    static STARS: RefCell<Option<earth::StarField>> = const {RefCell::new(None)};
    static EPHEMERIS: RefCell<Option<earth::Ephemeris>> = const {RefCell::new(None)};
}

#[unsafe(no_mangle)]
pub extern "C" fn wake_buffer() -> *mut f32 {
    SOURCES.with(|data| data.as_ptr().cast())
}

#[unsafe(no_mangle)]
pub extern "C" fn wake_inputs() -> usize {
    earth::WAKE_INPUTS
}

#[unsafe(no_mangle)]
pub extern "C" fn wake_side() -> usize {
    earth::WAKE_SIDE
}

#[unsafe(no_mangle)]
pub extern "C" fn wake_range() -> *const f32 {
    WAKE_RANGE.with(|data|data.as_ptr().cast())
}

#[unsafe(no_mangle)]
pub extern "C" fn wake_line_count() -> usize {
    WAKE_LINES.with_borrow(|lines|lines.len())
}

#[unsafe(no_mangle)]
pub extern "C" fn wake_lines() -> *const [f32;7] {
    WAKE_LINES.with_borrow(|lines|lines.as_ptr())
}

#[unsafe(no_mangle)]
pub extern "C" fn inspect_wake(east:f64,north:f64,tide:f64,contours:u32) -> *const [f32;3] {
    SOURCES.with_borrow(|data| WAKE.with_borrow_mut(|points| {
        let Some(range)=earth::inspect_wake(data,[east,north],tide,points) else {
            return std::ptr::null();
        };
        WAKE_RANGE.set(range);
        WAKE_LINES.with_borrow_mut(|lines|{
            let ready=if contours!=0 {
                earth::wake_contours(points,earth::WAKE_SIDE,tide,lines)
            } else {
                earth::wake_sources(data,[east,north],tide,lines)
            };
            ready.map_or(std::ptr::null(),|()| points.as_ptr())
        })
    }))
}

#[unsafe(no_mangle)]
pub extern "C" fn wave_buffer() -> *mut f32 {
    SEA.with(|data| data.as_ptr().cast())
}

#[unsafe(no_mangle)]
pub extern "C" fn wave_side() -> usize {
    earth::WAVE_SIDE
}

#[unsafe(no_mangle)]
pub extern "C" fn inspect_waves(
    east:f64,north:f64,eye_east:f64,eye_north:f64,mode:u32
) -> *const [f32;3] {
    let layer=match mode {
        1=>earth::WaveLayer::Wind,
        2=>earth::WaveLayer::Swell,
        _=>earth::WaveLayer::Combined,
    };
    SEA.with_borrow(|data| WAVES.with_borrow_mut(|points| {
        earth::inspect_water(data,[east,north],[eye_east,eye_north],layer,points)
            .map_or(std::ptr::null(),|()| points.as_ptr())
    }))
}

#[unsafe(no_mangle)]
pub extern "C" fn weather_inputs() -> *mut f64 {
    INPUTS.with(|values| values.as_ptr().cast())
}

#[unsafe(no_mangle)]
pub extern "C" fn weather_outputs() -> *const f64 {
    OUTPUTS.with(|values| values.as_ptr().cast())
}

#[unsafe(no_mangle)]
pub extern "C" fn kernel_buffer(size: usize) -> *mut u8 {
    BUFFER.with_borrow_mut(|buffer| {
        buffer.resize(size, 0);
        buffer.as_mut_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn install_kernel() -> bool {
    let Some(kernel) = earth::Ephemeris::from_de440s(BUFFER.take()) else {
        return false;
    };
    EPHEMERIS.set(Some(kernel));
    true
}

#[unsafe(no_mangle)]
pub extern "C" fn catalog_buffer(size: usize) -> *mut u8 {
    CATALOG.with_borrow_mut(|buffer| {
        buffer.resize(size, 0);
        buffer.as_mut_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn catalog_map(utc: f64) -> *const [f32; 4] {
    let Some(map) = CATALOG.with_borrow(|raw| earth::StarField::from_hipparcos(raw, utc)) else {
        return std::ptr::null();
    };
    let data = map.texels.as_ptr();
    STARS.set(Some(map));
    data
}

#[unsafe(no_mangle)]
pub extern "C" fn catalog_width() -> usize {
    earth::StarField::WIDTH
}

#[unsafe(no_mangle)]
pub extern "C" fn catalog_height() -> usize {
    STARS.with_borrow(|stars| {
        stars
            .as_ref()
            .map_or(0, |s| s.texels.len() / catalog_width())
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn weather_evaluate() -> i32 {
    let [
        east,
        north,
        rain,
        snow,
        hail,
        visibility,
        low,
        middle,
        high,
        utc,
        latitude,
        longitude,
        observer_east,
        observer_north,
        kelvin,
    ] = INPUTS.with_borrow(|i| *i);
    let weather = earth::Weather {
        east,
        north,
        kelvin,
        rain,
        snow,
        hail,
        visibility,
        layers: [low, middle, high],
        utc,
        latitude,
        longitude,
    };
    let Some(m) =
        EPHEMERIS.with_borrow(|e| weather.observe_at(e.as_ref(), [observer_east, observer_north]))
    else {
        return 1;
    };
    OUTPUTS.with_borrow_mut(|y| {
        y[..8].copy_from_slice(&[
            m.speed,
            m.bearing,
            m.snow_mix,
            m.precipitation,
            m.cover,
            f64::from(m.storm),
            m.range,
            m.storm_strength,
        ]);
        y[8..17].copy_from_slice(m.rotation.as_flattened());
        y[17..].copy_from_slice(m.bodies.as_flattened());
    });
    0
}

#[unsafe(no_mangle)]
pub extern "C" fn install_lamps() -> bool {
    LAMPS.with_borrow_mut(|grid| BUFFER.with_borrow(|buffer| grid.install(buffer)))
}

#[unsafe(no_mangle)]
pub extern "C" fn lamp_camera() -> *mut f32 {
    PROJECTION.with(RefCell::as_ptr).cast()
}

#[unsafe(no_mangle)]
pub extern "C" fn project_lamps() -> *const u32 {
    LAMPS.with_borrow_mut(|grid| {
        PROJECTION.with_borrow(|camera| {
            let data = grid.project(camera);
            ROWS.set(data.len() / 4 / earth::LAMP_GRID_WIDTH);
            data.as_ptr()
        })
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn lamp_rows() -> usize {
    ROWS.get()
}
