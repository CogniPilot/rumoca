//! Three.js bindings for the preview. The only shader hook is the existing
//! Lab codegen output for Rumoca.Rendering.LevelOfDetail.
mod sky;

use js_sys::{Array, Function, Object, Reflect};
use std::cell::OnceCell;
use wasm_bindgen::{JsCast, JsValue as J};

pub fn get(obj: &J, field: &str) -> J {
    Reflect::get(obj, &field.into()).unwrap()
}
pub fn set(obj: &J, field: &str, value: impl Into<J>) {
    Reflect::set(obj, &field.into(), &value.into()).unwrap();
}
pub fn call(obj: &J, method: &str, args: &[J]) -> J {
    get(obj, method)
        .unchecked_into::<Function>()
        .apply(obj, &args.iter().collect::<Array>())
        .unwrap()
}
fn create(class: &J, args: &[J]) -> J {
    Reflect::construct(
        class.unchecked_ref::<Function>(),
        &args.iter().collect::<Array>(),
    )
    .unwrap()
}
fn position(obj: &J, x: f64, y: f64, z: f64) {
    call(
        &get(obj, "position"),
        "set",
        &[x.into(), y.into(), z.into()],
    );
}

pub struct Layer {
    pub root: J,
    interval: J,
    mask: [f64; 2],
}
impl Layer {
    pub fn show(&mut self, mask: [f64; 2]) {
        if mask == self.mask {
            return;
        }
        self.mask = mask;
        set(&self.root, "visible", mask[1] > mask[0]);
        if mask[1] > mask[0] {
            call(
                &self.interval,
                "setXY",
                &[0.into(), mask[0].into(), mask[1].into()],
            );
            set(&self.interval, "needsUpdate", true);
        }
    }
}

pub struct Stage {
    three: J,
    hook: J,
    depth: J,
    scene: J,
    camera: J,
    pub renderer: J,
    sun: J,
    fog: J,
    sky: J,
    cover: [OnceCell<J>; 3],
    pub loader: J,
}

impl Stage {
    pub fn new(three: J, gltf: J, hook: J, canvas: &J) -> Self {
        let make = |name: &str, args: &[J]| create(&get(&three, name), args);
        let options = Object::new();
        set(&options, "canvas", canvas);
        set(&options, "antialias", true);
        let renderer = make("WebGLRenderer", &[options.into()]);
        let shadows = get(&renderer, "shadowMap");
        set(&shadows, "enabled", true);
        set(&shadows, "type", get(&three, "PCFShadowMap"));
        let scene = make("Scene", &[]);
        let camera = make(
            "PerspectiveCamera",
            &[32.into(), 1.into(), 0.4.into(), 12500.into()],
        );
        let horizon = make("Color", &[sky::HORIZON.into()]);
        set(&scene, "background", &horizon);
        let sky = sky::dome(&three);
        let fog = make("Fog", &[horizon, 500.into(), 2800.into()]);
        set(&scene, "fog", &fog);
        let fill = make(
            "HemisphereLight",
            &[0xd9eaff.into(), 0xd7c6b3.into(), 1.5.into()],
        );
        let sun = make("DirectionalLight", &[0xfff3e1.into(), 2.85.into()]);
        set(&sun, "castShadow", true);
        let shadow = get(&sun, "shadow");
        call(&get(&shadow, "mapSize"), "set", &[2048.into(), 2048.into()]);
        set(&shadow, "normalBias", 0.045);
        set(&shadow, "bias", -0.0001);
        call(
            &scene,
            "add",
            &[fill, sun.clone(), get(&sun, "target"), sky.clone()],
        );
        let depth = make("MeshDepthMaterial", &[]);
        set(&depth, "depthPacking", get(&three, "RGBADepthPacking"));
        set(&depth, "onBeforeCompile", &hook);
        Self {
            three,
            hook,
            depth,
            scene,
            camera,
            renderer,
            sun,
            fog,
            sky,
            cover: Default::default(),
            loader: create(&gltf, &[]),
        }
    }

    fn bind_mesh(&self, node: &J, interval: &J, mask: bool) {
        let geo = get(node, "geometry");
        let material = get(node, "material");
        let name = get(&material, "name").as_string();
        // Only repeating land cover shares a material. LOD coverage lives on the geometry.
        let slot = ["Lawn", "Pale paving", "Dark paving"]
            .iter()
            .position(|&n| Some(n) == name.as_deref());
        let mat = if let Some(i) = slot {
            let shared = self.cover[i].get_or_init(|| material.clone());
            set(node, "material", shared);
            shared
        } else {
            &material
        };
        let texture = get(mat, "map");
        if !texture.is_null() && !texture.is_undefined() {
            set(&texture, "anisotropy", 4);
        }
        let ground = slot.is_some() || matches!(name.as_deref(), Some("Ground" | "Contact"));
        set(node, "castShadow", !ground);
        set(node, "receiveShadow", true);
        if mask {
            call(&geo, "setAttribute", &["coverage".into(), interval.clone()]);
            set(mat, "onBeforeCompile", &self.hook);
            set(node, "customDepthMaterial", &self.depth);
        }
    }

    pub fn layer(&self, gltf: J, mask: bool) -> Layer {
        let root = get(&gltf, "scene");
        let data = js_sys::Float32Array::new_with_length(2);
        let interval = create(
            &get(&self.three, "InstancedBufferAttribute"),
            &[data.into(), 2.into()],
        );
        let mut stack = vec![root.clone()];
        while let Some(node) = stack.pop() {
            if get(&node, "isMesh").is_truthy() {
                self.bind_mesh(&node, &interval, mask);
            }
            stack.extend(Array::from(&get(&node, "children")).iter());
        }
        set(&root, "visible", false);
        call(&self.scene, "add", std::slice::from_ref(&root));
        Layer {
            root,
            interval,
            mask: [0., 0.],
        }
    }

    pub fn resize(&self, w: f64, h: f64, scale: f64) {
        call(&self.renderer, "setPixelRatio", &[scale.min(1.6).into()]);
        call(
            &self.renderer,
            "setSize",
            &[w.into(), h.into(), false.into()],
        );
        set(&self.camera, "aspect", w / h);
        call(&self.camera, "updateProjectionMatrix", &[]);
    }

    pub fn render(&self, orbit: &crate::orbit::Orbit, elevation: f64) {
        let (x, z, r) = (orbit.x, orbit.z, orbit.range);
        let (s, c) = orbit.yaw.sin_cos();
        let (up, flat) = orbit.pitch.sin_cos();
        set(&self.camera, "fov", orbit.fov());
        set(&self.camera, "near", (r * 0.015).clamp(0.08, 5.));
        call(&self.camera, "updateProjectionMatrix", &[]);
        position(
            &self.camera,
            x - r * s * flat,
            elevation + r * up,
            z + r * c * flat,
        );
        call(
            &get(&self.sky, "position"),
            "copy",
            &[get(&self.camera, "position")],
        );
        call(
            &self.camera,
            "lookAt",
            &[x.into(), elevation.into(), z.into()],
        );
        set(&self.fog, "near", (r * 0.9).max(130.));
        set(&self.fog, "far", r * 1.6 + 2000.);
        let span = (r * 0.65).clamp(56., 1480.);
        let shadow = get(&get(&self.sun, "shadow"), "camera");
        for (field, value) in [
            ("left", -span),
            ("right", span),
            ("top", span),
            ("bottom", -span),
            ("far", span * 5.),
        ] {
            set(&shadow, field, value);
        }
        call(&shadow, "updateProjectionMatrix", &[]);
        position(&get(&self.sun, "target"), x, elevation, z);
        let [dx, dy, dz] = sky::SUN;
        position(
            &self.sun,
            x + dx * span,
            elevation + dy * span,
            z + dz * span,
        );
        call(
            &self.renderer,
            "render",
            &[self.scene.clone(), self.camera.clone()],
        );
    }
}
