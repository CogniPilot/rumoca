//! Orbit a ground point. Inputs move a target pose, sampled by the animation loop.
use std::{
    cell::RefCell,
    f64::consts::{PI, TAU},
    rc::Rc,
};
use wasm_bindgen::{JsCast, closure::Closure};
use web_sys::{
    Event, EventTarget, HtmlCanvasElement, HtmlElement, KeyboardEvent, PointerEvent, WheelEvent,
};

#[derive(Clone, Copy, PartialEq)]
struct Pose {
    x: f64,
    z: f64,
    yaw: f64,
    pitch: f64,
    range: f64,
}

#[derive(Clone, Copy)]
struct Pointer {
    id: i32,
    x: f64,
    y: f64,
}

impl Pointer {
    fn read(e: &PointerEvent) -> Self {
        Self {
            id: e.pointer_id(),
            x: e.client_x().into(),
            y: e.client_y().into(),
        }
    }

    fn separation(self, other: Self) -> f64 {
        (self.x - other.x).hypot(self.y - other.y).max(8.)
    }
}

pub struct Orbit {
    pub x: f64,
    pub z: f64,
    pub yaw: f64,
    pub pitch: f64,
    pub range: f64,
    half_width: f64,
    home: Pose,
    goal: Pose,
    pointers: Vec<Pointer>,
}

impl Orbit {
    pub fn new(x: f64, z: f64, yaw: f64, pitch: f64, range: f64, half_width: f64) -> Self {
        let range = range.clamp(1., 5600.);
        let home = Pose {
            x,
            z,
            yaw,
            pitch,
            range,
        };
        Self {
            x,
            z,
            yaw,
            pitch,
            range,
            half_width,
            home,
            goal: home,
            pointers: Vec::new(),
        }
    }

    pub fn update(&mut self, dt: f64) -> bool {
        let current = Pose {
            x: self.x,
            z: self.z,
            yaw: self.yaw,
            pitch: self.pitch,
            range: self.range,
        };
        if current == self.goal || dt <= 0. {
            return false;
        }
        // Exponential easing in seconds gives the same motion at different frame rates.
        let decay = (-12. * dt).exp();
        let ease = |from: f64, to: f64, tolerance: f64| {
            let remaining = (from - to) * decay;
            if remaining.abs() < tolerance {
                to
            } else {
                to + remaining
            }
        };
        self.x = ease(self.x, self.goal.x, 0.001);
        self.z = ease(self.z, self.goal.z, 0.001);
        self.yaw = ease(self.yaw, self.goal.yaw, 1e-6);
        self.pitch = ease(self.pitch, self.goal.pitch, 1e-6);
        self.range = ease(self.range, self.goal.range, 0.001);
        true
    }

    pub fn fov(&self) -> f64 {
        32. + 24. * ((25. - self.range) / 24.).clamp(0., 1.)
    }
    fn zoom(&mut self, factor: f64) {
        self.goal.range = (self.goal.range * factor).clamp(1., 5600.);
        if self.goal.range >= 4. {
            self.goal.pitch = self.goal.pitch.max(0.);
        }
    }

    fn pan(&mut self, right: f64, forward: f64) {
        let (s, c) = self.yaw.sin_cos();
        let w = self.half_width;
        self.goal.x = (self.goal.x + right * c + forward * s).clamp(-w, w);
        self.goal.z = (self.goal.z + right * s - forward * c).clamp(-w, w);
    }

    fn fly_to(&mut self, pose: Pose) {
        self.goal = pose;
        // After multiple turns, return by the shortest arc.
        self.goal.yaw = self.yaw + (pose.yaw - self.yaw + PI).rem_euclid(TAU) - PI;
    }

    fn overview(&mut self, canvas: &HtmlCanvasElement) {
        let pitch = 84_f64.to_radians();
        // The near pair of corners has the largest projected extent on a narrow display.
        let aspect = f64::from(canvas.client_width()) / f64::from(canvas.client_height().max(1));
        let fit =
            self.half_width * (pitch.cos() + 1. / (16_f64.to_radians().tan() * aspect.min(1.)));
        self.fly_to(Pose {
            x: 0.,
            z: 0.,
            yaw: 0.,
            pitch,
            range: (fit * 1.04).clamp(3950., 5600.),
        });
    }

    fn action(&mut self, key: &str) -> bool {
        let step = (self.goal.range * 0.045).max(1.4);
        match key {
            "ArrowUp" | "w" | "W" => self.pan(0., step),
            "ArrowDown" | "s" | "S" => self.pan(0., -step),
            "ArrowRight" | "d" | "D" => self.pan(step, 0.),
            "ArrowLeft" | "a" | "A" => self.pan(-step, 0.),
            "closer" | "+" | "=" => self.zoom(1. / 1.5),
            "further" | "-" | "_" => self.zoom(1.5),
            "reset" | "r" | "R" => self.fly_to(self.home),
            _ => return false,
        }
        true
    }

    fn drag(&mut self, e: &PointerEvent) {
        let next = Pointer::read(e);
        let Some(index) = self.pointers.iter().position(|p| p.id == next.id) else {
            return;
        };
        let old = std::mem::replace(&mut self.pointers[index], next);
        let (mut dx, mut dy) = (next.x - old.x, next.y - old.y);
        if self.pointers.len() == 2 {
            let other = self.pointers[1 - index];
            self.zoom(old.separation(other) / next.separation(other));
            // Only one finger moved in this event, so the midpoint moves half as far.
            dx *= 0.5;
            dy *= 0.5;
        } else if !e.shift_key() && e.buttons() & 2 == 0 {
            self.goal.yaw += dx * 0.005;
            self.goal.pitch = (self.goal.pitch + dy * 0.005).clamp(
                if self.goal.range < 4. {
                    -30_f64.to_radians()
                } else {
                    0.
                },
                88_f64.to_radians(),
            );
            return;
        }
        // Convert screen motion to metres at the pivot using the current field of view.
        let scale =
            2. * self.range.max(5.) * (0.5 * self.fov()).to_radians().tan() / canvas_height(e);
        self.pan(-dx * scale, dy * scale / self.pitch.sin().max(0.15));
    }
}

fn canvas_height(e: &Event) -> f64 {
    let canvas = e
        .current_target()
        .unwrap()
        .unchecked_into::<HtmlCanvasElement>();
    canvas.client_height().max(1).into()
}

fn on<E: JsCast>(
    target: &EventTarget,
    name: &str,
    orbit: &Rc<RefCell<Orbit>>,
    handle: impl Fn(&mut Orbit, &E) + 'static,
) {
    let state = orbit.clone();
    let callback = Closure::<dyn FnMut(Event)>::own_aborting(move |event: Event| {
        handle(&mut state.borrow_mut(), event.unchecked_ref());
    });
    target
        .add_event_listener_with_callback(name, callback.into_js_value().unchecked_ref())
        .unwrap();
}

fn keyboard(orbit: &mut Orbit, e: &KeyboardEvent) {
    if e.alt_key() || e.meta_key() || e.ctrl_key() || e.is_composing() {
        return;
    }
    if let Some(el) = e.target().and_then(|t| t.dyn_into::<HtmlElement>().ok())
        && (el.is_content_editable()
            || matches!(el.tag_name().as_str(), "INPUT" | "TEXTAREA" | "SELECT"))
    {
        return;
    }
    if orbit.action(&e.key()) {
        e.prevent_default();
    }
}

pub fn attach(orbit: Rc<RefCell<Orbit>>, canvas: HtmlCanvasElement) {
    on(&canvas, "wheel", &orbit, |o, e: &WheelEvent| {
        e.prevent_default();
        let units = match e.delta_mode() {
            WheelEvent::DOM_DELTA_LINE => 16.,
            WheelEvent::DOM_DELTA_PAGE => canvas_height(e),
            _ => 1.,
        };
        o.zoom((e.delta_y() * units * 0.0015).exp());
    });
    on(&canvas, "contextmenu", &orbit, |_, e: &Event| {
        e.prevent_default()
    });
    on(&canvas, "pointerdown", &orbit, |o, e: &PointerEvent| {
        if !matches!(e.button(), 0 | 2) || o.pointers.len() >= 2 {
            return;
        }
        e.prevent_default();
        let target = e
            .current_target()
            .unwrap()
            .unchecked_into::<HtmlCanvasElement>();
        let _ = target.set_pointer_capture(e.pointer_id());
        o.pointers.push(Pointer::read(e));
    });
    on(&canvas, "pointermove", &orbit, Orbit::drag);
    for name in ["pointerup", "pointercancel", "lostpointercapture"] {
        on(&canvas, name, &orbit, |o, e: &PointerEvent| {
            o.pointers.retain(|p| p.id != e.pointer_id());
        });
    }
    let window = web_sys::window().unwrap();
    on(&window, "keydown", &orbit, keyboard);
    on(&window, "blur", &orbit, |o, _: &Event| o.pointers.clear());
    let document = window.document().unwrap();
    if let Some(button) = document.get_element_by_id("overview") {
        on(&button, "click", &orbit, move |o, _: &Event| {
            o.overview(&canvas)
        });
    }
    for id in ["closer", "further", "reset"] {
        if let Some(button) = document.get_element_by_id(id) {
            on(&button, "click", &orbit, move |o, _: &Event| {
                o.action(id);
            });
        }
    }
}
