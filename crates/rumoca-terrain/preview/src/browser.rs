//! Browser event loop and streaming. No external network dependencies.
use crate::{
    Plan, Tile, View,
    orbit::{self, Orbit},
    scene::{Layer, Stage, call, get},
};
use js_sys::{Float32Array, Promise};
use std::{
    cell::{Cell, RefCell},
    collections::{BTreeMap, BTreeSet},
    rc::Rc,
};
use wasm_bindgen::{JsCast, JsValue as J, closure::Closure, prelude::wasm_bindgen};
use wasm_bindgen_futures::{JsFuture, spawn_local};
use web_sys::{Element, HtmlCanvasElement, Response, UrlSearchParams};

fn window() -> web_sys::Window {
    web_sys::window().unwrap()
}
fn element(name: &str) -> Element {
    window()
        .document()
        .unwrap()
        .get_element_by_id(name)
        .unwrap()
}
fn label(id: &str, value: &str) {
    let e = element(id);
    if e.text_content().as_deref() != Some(value) {
        e.set_text_content(Some(value));
    }
}

async fn fetch(path: &str) -> Result<Response, J> {
    let resp = JsFuture::from(window().fetch_with_str(path))
        .await?
        .dyn_into::<Response>()?;
    if !resp.ok() {
        return Err(format!("Could not load {path}").into());
    }
    Ok(resp)
}

type Inbox = Rc<RefCell<Vec<(String, Result<J, J>)>>>;

struct Preview {
    site: String,
    size: f64,
    ground: Vec<f32>,
    orbit: Rc<RefCell<Orbit>>,
    mode: Rc<Cell<i8>>,
    stage: Stage,
    plan: Plan,
    inbox: Inbox,
    tiles: BTreeMap<Tile, Layer>,
    pending: BTreeMap<String, Option<Tile>>,
    failed: BTreeSet<String>,
    extras: Vec<Layer>,
    screen: [f64; 3],
    last: f64,
    dirty: bool,
    selected: i8,
}
impl Preview {
    fn request(&mut self, name: String, tile: Option<Tile>) {
        if self.pending.contains_key(&name) || self.failed.contains(&name) {
            return;
        }
        let path = format!("{}/{}", self.site, name);
        self.pending.insert(name.clone(), tile);
        let queue = self.inbox.clone();
        let promise =
            call(&self.stage.loader, "loadAsync", &[path.into()]).unchecked_into::<Promise>();
        spawn_local(async move {
            let result = JsFuture::from(promise).await;
            queue.borrow_mut().push((name, result));
        });
    }

    fn arrivals(&mut self) {
        let results = std::mem::take(&mut *self.inbox.borrow_mut());
        for (name, result) in results {
            let tile = self.pending.remove(&name).unwrap();
            self.dirty = true;
            match result {
                Ok(gltf) => {
                    let layer = self.stage.layer(gltf, tile.is_some());
                    if let Some(key) = tile {
                        self.plan.resident.insert(key);
                        self.tiles.insert(key, layer);
                    } else {
                        self.extras.push(layer);
                    }
                }
                Err(error) => {
                    web_sys::console::error_1(&error);
                    label("error", &format!("Could not load {name}. Reload to retry."));
                    self.failed.insert(name);
                }
            }
        }
    }

    fn height(&self, x: f64, z: f64) -> f64 {
        let coord = |p: f64| ((p / self.size + 0.5) * 512.).clamp(0., 511.9999);
        let (u, v) = (coord(x), coord(z));
        let i = u as usize + v as usize * 513;
        let (x, z) = (u.fract(), v.fract());
        let sample = |offset: usize| f64::from(self.ground[i + offset]);
        sample(0) * (1. - x.max(z))
            + sample(514) * x.min(z)
            + sample(if x >= z { 1 } else { 513 }) * (x - z).abs()
    }

    fn progress(&self, view: &View) {
        let mut weights = [0.; 4];
        for (tile, [lo, hi]) in &self.plan.draw {
            if tile.distance(view) < 1e-6 {
                weights[tile.level as usize] += hi - lo;
            }
        }
        let max = weights.iter().copied().fold(0., f64::max);
        let active = weights.iter().position(|&v| v == max).unwrap();
        let mut levels = vec![];
        for (n, amount) in weights.iter().enumerate() {
            if *amount > 0.005 {
                levels.push(format!("{n}"));
            }
        }
        let state = if levels.is_empty() {
            "Loading terrain".into()
        } else {
            format!(
                "LOD {}  ·  {}",
                levels.join(" / "),
                ["Region", "Aerial", "Buildings", "Materials"][active]
            )
        };
        label("state", &state);
        let busy = if self.pending.is_empty() {
            String::new()
        } else {
            format!("  ·  loading {}", self.pending.len())
        };
        label(
            "stats",
            &format!(
                "{:.0} m range  ·  {} tiles{busy}",
                view.range,
                self.plan.draw.len()
            ),
        );
    }

    fn frame(&mut self, time: f64) {
        let dt = ((time - self.last) * 0.001).clamp(0., 0.1);
        self.last = time;
        self.arrivals();
        let screen = [
            window().inner_width().unwrap().as_f64().unwrap().max(1.),
            window().inner_height().unwrap().as_f64().unwrap().max(1.),
            window().device_pixel_ratio(),
        ];
        if self.screen != screen {
            self.stage.resize(screen[0], screen[1], screen[2]);
            self.screen = screen;
            self.dirty = true;
        }
        self.dirty |= self.orbit.borrow_mut().update(dt);
        if !self.dirty && self.selected == self.mode.get() && !self.plan.changing {
            return;
        }
        self.dirty = false;
        self.selected = self.mode.get();
        let cam = self.orbit.borrow();
        let view = View {
            x: cam.x,
            z: cam.z,
            size: self.size,
            range: cam.range,
            focal: screen[1] * 0.5 / (0.5 * cam.fov()).to_radians().tan(),
            selected: self.selected,
            elapsed: dt,
        };
        drop(cam);
        self.plan.update(&view);
        for key in self.plan.queue.clone() {
            if self.pending.len() >= 6 {
                break;
            }
            self.request(key.path(), Some(key));
        }
        for (key, layer) in &mut self.tiles {
            layer.show(self.plan.draw.get(key).copied().unwrap_or_default());
        }
        for layer in &mut self.extras {
            layer.show(if self.tiles.is_empty() {
                [0., 0.]
            } else {
                [0., 1.]
            });
        }
        self.progress(&view);
        let h = self.height(view.x, view.z);
        self.stage.render(
            &self.orbit.borrow(),
            h + 1.65 + 3.35 * ((view.range - 1.) / 24.).clamp(0., 1.),
        );
    }
}

fn modes(selected: i8) -> Rc<Cell<i8>> {
    let mode = Rc::new(Cell::new(selected));
    for n in -1..=3 {
        let state = mode.clone();
        let action = Closure::<dyn Fn()>::new(move || {
            state.set(n);
            buttons(n);
        });
        element(&format!("mode{n}"))
            .add_event_listener_with_callback("click", action.as_ref().unchecked_ref())
            .unwrap();
        action.forget();
    }
    buttons(selected);
    mode
}
fn buttons(selected: i8) {
    for n in -1..=3 {
        element(&format!("mode{n}"))
            .set_attribute("aria-pressed", if n == selected { "true" } else { "false" })
            .unwrap();
    }
}

fn animate(mut app: Preview) {
    let renderer = app.stage.renderer.clone();
    let tick = Closure::<dyn FnMut(f64)>::new(move |time| app.frame(time));
    call(&renderer, "setAnimationLoop", &[tick.into_js_value()]);
}

async fn open(three: J, gltf: J, hook: J) -> Result<(), J> {
    let query = UrlSearchParams::new_with_str(&window().location().search()?)?;
    let site = if query.get("site").as_deref() == Some("lafayette") {
        "lafayette"
    } else {
        "indianapolis"
    };
    element(site).set_attribute("aria-current", "page")?;
    let number = |name: &str, default: f64| {
        query
            .get(name)
            .and_then(|s| s.parse().ok())
            .filter(|n: &f64| n.is_finite())
            .unwrap_or(default)
    };
    let sizes = JsFuture::from(fetch("sites.json").await?.json()?).await?;
    let size = get(&sizes, site).as_f64().unwrap();
    let data = JsFuture::from(fetch(&format!("{site}/ground.bin")).await?.array_buffer()?).await?;
    let ground = Float32Array::new(&data).to_vec();
    if ground.len() != 513 * 513 {
        return Err("Invalid elevation grid".into());
    }
    let canvas = element("view").dyn_into::<HtmlCanvasElement>()?;
    let stage = Stage::new(three, gltf, hook, &canvas);
    let lafayette = site == "lafayette";
    let street = query.get("view").as_deref() == Some("street");
    element("street").set_attribute("href", &format!("?site={site}&view=street"))?;
    let (x, z, yaw) = match (lafayette, street) {
        (true, true) => (-596.6, -536.7, -90.19),
        (false, true) => (376.2, 846.5, 91.78),
        (true, false) => (-115., 554., 24.),
        (false, false) => (673., 420., -32.),
    };
    let orbit = Rc::new(RefCell::new(Orbit::new(
        number("x", x),
        number("z", z),
        number("yaw", yaw).to_radians(),
        number("pitch", if street { 0.5 } else { 32. }).to_radians(),
        number("range", if street { 1. } else { 232. }),
        size / 2.,
    )));
    orbit::attach(orbit.clone(), canvas);
    let mode = modes(number("lod", -1.).clamp(-1., 3.) as i8);
    let mut preview = Preview {
        site: site.into(),
        size,
        ground,
        mode,
        orbit,
        stage,
        plan: Plan::default(),
        inbox: Rc::default(),
        tiles: BTreeMap::new(),
        pending: BTreeMap::new(),
        failed: BTreeSet::new(),
        extras: Vec::new(),
        screen: [0.; 3],
        last: 0.,
        dirty: true,
        selected: -1,
    };
    preview.request(Tile::ROOT.path(), Some(Tile::ROOT));
    preview.request("trees.glb".into(), None);
    preview.request("streets.glb".into(), None);
    preview.request("parked.glb".into(), None);
    animate(preview);
    Ok(())
}

#[wasm_bindgen]
pub async fn start(three: J, gltf: J, hook: J) {
    console_error_panic_hook::set_once();
    if let Err(error) = open(three, gltf, hook).await {
        web_sys::console::error_1(&error);
        label(
            "error",
            "Unable to start preview. Check terrain files and WebGL 2 support.",
        );
    }
}
