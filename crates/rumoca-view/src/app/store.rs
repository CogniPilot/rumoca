use super::description::Settings;
#[cfg(not(target_arch = "wasm32"))]
fn path() -> Option<std::path::PathBuf> {
    Some(dirs::config_dir()?.join("rumoca/display.json"))
}
pub fn load() -> Option<Settings> {
    #[cfg(not(target_arch = "wasm32"))]
    let text = std::fs::read_to_string(path()?).ok()?;
    #[cfg(target_arch = "wasm32")]
    let text = web_sys::window()?
        .local_storage()
        .ok()??
        .get_item("rumoca.display")
        .ok()??;
    serde_json::from_str(&text).ok()
}
pub fn save(settings: &Settings) -> Result<(), ()> {
    let text = serde_json::to_string(settings).map_err(|_| ())?;
    #[cfg(not(target_arch = "wasm32"))]
    {
        let path = path().ok_or(())?;
        std::fs::create_dir_all(path.parent().ok_or(())?).map_err(|_| ())?;
        std::fs::write(path, text).map_err(|_| ())
    }
    #[cfg(target_arch = "wasm32")]
    web_sys::window()
        .ok_or(())?
        .local_storage()
        .map_err(|_| ())?
        .ok_or(())?
        .set_item("rumoca.display", &text)
        .map_err(|_| ())
}
