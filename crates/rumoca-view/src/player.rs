//! Prepared scenario player. Pose, telemetry and links are read at the same committed time.
use super::{
    Buttons, Panel,
    scenery::{Scenery, placement_rows},
};
#[cfg(target_arch = "wasm32")]
use getrandom as _;
use rumoca_sim::SimulationSession;
use std::collections::BTreeSet;
#[cfg(all(feature = "browser", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

#[derive(Default)]
struct Keyboard {
    held: BTreeSet<String>,
    tapped: BTreeSet<String>,
}

impl Buttons for Keyboard {
    fn held(&self, code: &str) -> bool {
        self.held.contains(code)
    }
    fn tapped(&self, code: &str) -> bool {
        self.tapped.contains(code)
    }
}

#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
pub struct Player {
    session: SimulationSession,
    motion: super::Tachometers,
    pacer: super::StepPacer,
    panel: Panel,
    keys: Keyboard,
    outputs: Vec<String>,
    position: Option<[f64; 3]>,
    scenery: Scenery,
    reset: bool,
    status: String,
}

#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
impl Player {
    #[cfg_attr(
        all(feature = "browser", target_arch = "wasm32"),
        wasm_bindgen(constructor)
    )]
    pub fn open(image: &[u8], entity: &str, preset: bool, links: usize) -> Result<Player, String> {
        let mut panel = if entity.is_empty() {
            Panel::default()
        } else {
            Panel::for_entity(entity)?
        };
        let session = SimulationSession::from_image(image).map_err(|e| e.to_string())?;
        panel.connect(session.input_names())?;
        let layout = panel.outputs(preset, links);
        let count = match layout.link_count_query() {
            Some(name) => session.get(name).map_err(|err| err.to_string())?,
            None => None,
        };
        let outputs = layout.bind(count)?;
        let mut player = Self {
            session,
            motion: super::Tachometers::default(),
            pacer: super::StepPacer::default(),
            panel,
            keys: Keyboard::default(),
            outputs,
            position: None,
            scenery: Scenery::default(),
            reset: false,
            status: String::new(),
        };
        player.panel.initialize(&player.values()?)?;
        Ok(player)
    }

    pub fn mount_scenery(&mut self, values: &[f64]) -> Result<(), String> {
        if self.position.is_some() {
            return Err("Mount static scenery before the first frame".into());
        }
        let (solids, extra) = values.as_chunks::<7>();
        if !extra.is_empty() {
            return Err("Incomplete static solid".into());
        }
        let capacity = placement_rows(self.session.input_names().iter().map(String::as_str));
        self.scenery = Scenery::build(capacity, solids.iter().copied())?;
        Ok(())
    }
    pub fn active_solids(&self) -> usize {
        self.scenery.active_count()
    }
    pub fn outputs(&self) -> Vec<String> {
        self.outputs.clone()
    }
    pub fn values(&self) -> Result<Vec<f64>, String> {
        let values = self
            .session
            .selected_values(&self.outputs)
            .map_err(|e| e.to_string())?;
        values
            .into_iter()
            .zip(&self.outputs)
            .map(|(x, k)| {
                x.filter(|x| x.is_finite())
                    .ok_or_else(|| format!("Missing or nonfinite output {k}"))
            })
            .collect()
    }
    pub fn keys(&self) -> Vec<String> {
        self.panel.keys().map(str::to_owned).collect()
    }
    pub fn help(&self) -> String {
        self.panel.help()
    }
    pub fn interval(&self, requested: f64) -> f64 {
        self.pacer.interval(requested)
    }
    pub fn tick(&mut self, now_ms: f64, speed: f64) -> f64 {
        let now = std::time::Duration::from_secs_f64(now_ms * 0.001);
        self.pacer.tick(now, speed)
    }

    pub fn wait_ms(&self, now_ms: f64) -> f64 {
        let now = std::time::Duration::from_secs_f64(now_ms * 0.001);
        self.pacer.wait(now).as_secs_f64() * 1000.
    }

    pub fn observe(&mut self, advanced: f64, wall: f64) {
        self.pacer.observe(advanced, wall);
    }
    pub fn time(&self) -> f64 {
        self.session.time()
    }
    pub fn swept_links(&self) -> Vec<u32> {
        self.motion.slots()
    }
    pub fn instrument_detail(&self) -> String {
        self.motion.detail()
    }
    pub fn status(&self) -> String {
        self.status.clone()
    }
    pub fn key(&mut self, code: String, down: bool) {
        if !down {
            self.keys.held.remove(&code);
        } else if self.keys.held.insert(code.clone()) {
            self.keys.tapped.insert(code);
        }
    }
    pub fn blur(&mut self) {
        self.keys = Keyboard::default();
    }

    pub fn frame(&mut self, dt: f64) -> Result<Vec<f64>, String> {
        if !(0.0..=super::pacing::MAX_INTERVAL).contains(&dt) {
            return Err("Invalid interactive frame interval".into());
        }
        self.reset |= self.panel.update(&self.keys, dt);
        self.keys.tapped.clear();
        if self.reset {
            self.panel.reset();
            self.scenery.reset();
            self.session.reset(0.).map_err(|e| e.to_string())?;
            self.reset = false;
        } else if dt > 0. {
            let mut inputs = self.panel.inputs();
            let point = self
                .position
                .ok_or("Read the initial pose before stepping")?;
            self.scenery.update(point, &mut inputs)?;
            if !inputs.is_empty() {
                let commands = inputs
                    .iter()
                    .map(|(id, x)| (id.as_str(), *x))
                    .collect::<Vec<_>>();
                self.session
                    .set_inputs(&commands)
                    .map_err(|e| e.to_string())?;
            }
            self.session.step(dt).map_err(|e| e.to_string())?;
        }
        let mut rows = self.values()?;
        let frame = self.panel.sample(&rows)?;
        self.position = frame.pose.first_chunk().copied();
        self.motion
            .sample(&self.panel, frame.readouts, self.session.time());
        (self.status, self.reset) = self.panel.message(frame.readouts, self.session.time());
        rows.drain(7..7 + self.panel.readouts.len());
        Ok(rows)
    }
}

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
#[wasm_bindgen]
impl Player {
    pub fn inputs(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(&self.panel.inputs())?)
    }

    pub fn shortcuts(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(&self.panel.shortcuts())?)
    }

    pub fn receipt(&self) -> Result<JsValue, JsValue> {
        use serde::Serialize;
        let serializer = serde_wasm_bindgen::Serializer::new().serialize_maps_as_objects(true);
        Ok(self.session.execution_receipt().serialize(&serializer)?)
    }
}
