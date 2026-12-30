#[cfg(any(
    feature = "desktop",
    all(feature = "web-scene", target_arch = "wasm32")
))]
pub mod earth;
#[cfg(all(feature = "native-fmi", not(target_arch = "wasm32")))]
pub mod fmu;
#[cfg(feature = "hud")]
pub mod hud;
#[cfg(any(
    feature = "desktop",
    all(feature = "web-scene", target_arch = "wasm32")
))]
mod mipmaps;
#[cfg(all(feature = "multiplayer", not(target_arch = "wasm32")))]
pub mod multiplayer;
#[cfg(any(
    feature = "desktop",
    all(
        any(feature = "web-scene", feature = "web-ocean"),
        target_arch = "wasm32"
    )
))]
pub mod ocean_water;
#[cfg(all(feature = "desktop", not(target_arch = "wasm32")))]
pub mod renderer;
#[cfg(all(feature = "web", target_arch = "wasm32"))]
mod web;
#[cfg(all(feature = "web-ocean", target_arch = "wasm32"))]
mod web_ocean;
#[cfg(all(feature = "web-scene", target_arch = "wasm32"))]
mod web_scene;

pub type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
