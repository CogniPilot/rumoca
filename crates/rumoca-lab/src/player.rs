//! Prepared scenario player. Pose, telemetry and links are read at the same committed time.
mod inputs;

use super::{
    Buttons, Panel,
    scenery::{
        Scenery, placement_rows,
        shore::{Shore, WaterContacts},
    },
};
#[cfg(all(feature = "browser", target_arch = "wasm32"))]
use crate::timing::{predictor, solve};
#[cfg(target_arch = "wasm32")]
use getrandom as _;
use rumoca_sim::SimulationSession;
use std::collections::{BTreeMap, BTreeSet};
#[cfg(all(feature = "browser", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
fn default_graph(model: &rumoca_ir_solve::SolveModel) -> Result<solve::Export, String> {
    solve::Export::from_model(model, &solve::Selection::default())
}

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
struct DerivativeTrial {
    expected: u64,
    warmup: usize,
    remaining: usize,
    calls: u64,
    samples: Vec<u64>,
}

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
impl DerivativeTrial {
    fn new(expected: u64, steps: usize) -> Self {
        let n = steps.clamp(1, 128);
        Self {
            expected,
            warmup: n,
            remaining: n,
            calls: 0,
            samples: vec![],
        }
    }

    fn step<T>(&mut self, run: impl FnOnce() -> T) -> T {
        if self.warmup > 0 || self.remaining == 0 {
            self.warmup = self.warmup.saturating_sub(1);
            return run();
        }
        let (result, timing) = rumoca_sim::measure_derivative_rhs(run);
        self.remaining -= 1;
        self.calls += timing.calls;
        self.samples.extend(timing.samples_ns);
        result
    }

    fn result(&self) -> Option<crate::timing::predictor::Check> {
        // Discard a window containing timer ties. Keeping only nonzero
        // durations overstates short evaluations on coarse browser clocks.
        if self.calls != self.samples.len() as u64 {
            return None;
        }
        crate::timing::predictor::check_prediction(self.expected, &self.samples)
    }
}

#[derive(Default)]
struct Keyboard {
    pad: crate::gamepad::Sticks,
    held: BTreeSet<String>,
    tapped: BTreeMap<String, usize>,
}

impl Keyboard {
    fn event(&mut self, code: String, down: bool) {
        if !down {
            self.held.remove(&code);
        } else if self.held.insert(code.clone()) {
            *self.tapped.entry(code).or_default() += 1;
        }
    }

    fn advance(&mut self) {
        // Deliver a second complete press received between frames on the
        // next input sample. All keys in a chord still land on one sample.
        self.tapped.retain(|_, count| {
            *count -= 1;
            *count != 0
        });
    }
}

impl Buttons for Keyboard {
    fn pressure(&self, code: &str) -> f64 {
        self.pad.pressure(code)
    }
    fn held(&self, code: &str) -> bool {
        self.held.contains(code)
    }
    fn tapped(&self, code: &str) -> bool {
        self.tapped.contains_key(code)
    }
}

#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
pub struct Player {
    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    trial: Option<DerivativeTrial>,
    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pending_plan: Option<Result<solve::Export, String>>,
    session: SimulationSession,
    commands: inputs::Commands,
    motion: super::Tachometers,
    pacer: super::StepPacer,
    panel: Panel,
    keys: Keyboard,
    outputs: super::OutputQuery,
    instruments: Vec<f64>,
    position: Option<[f64; 3]>,
    circuit: Option<crate::traffic::Circuit>,
    scenery: Scenery,
    ground_patch: Option<[f64; 5]>,
    water_contacts: WaterContacts,
    environment: crate::environment::Environment,
    sea: crate::water::Sampler,
    component_loss: [f64; 7],
    damage_dirty: bool,
    carried: Vec<f64>,
    instances: Vec<f64>,
    points: Vec<f32>,
    terminal_pose: Option<Vec<f64>>,
    aftermath: f64,
    status: String,
}

#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
impl Player {
    #[cfg_attr(
        all(feature = "browser", target_arch = "wasm32"),
        wasm_bindgen(constructor)
    )]
    pub fn open(image: &[u8], entity: &str, preset: bool, links: usize) -> Result<Player, String> {
        let session = SimulationSession::from_image(image).map_err(|e| e.to_string())?;
        Self::connect(session, entity, preset, links)
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pub fn hardware_plan(
        &mut self,
        image: &[u8],
        profile: &str,
        steps: usize,
    ) -> Result<String, String> {
        let export =
            SimulationSession::inspect_model(image, default_graph).map_err(|e| e.to_string())??;
        self.plan(export, profile, steps)
    }

    /// Consume the checked graph once. An unsupported projection is advisory
    /// and cannot prevent the prepared session from starting.
    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pub fn prepared_hardware_plan(
        &mut self,
        profile: &str,
        steps: usize,
    ) -> Result<String, String> {
        let export = self
            .pending_plan
            .take()
            .ok_or("No pending hardware plan")??;
        self.plan(export, profile, steps)
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    fn plan(
        &mut self,
        export: solve::Export,
        profile: &str,
        steps: usize,
    ) -> Result<String, String> {
        #[derive(serde::Deserialize)]
        struct Inputs {
            processor: Vec<crate::timing::processor::Sample>,
            device: Vec<crate::timing::probes::Observation>,
        }
        let input: Inputs = serde_json::from_str(profile).map_err(|e| e.to_string())?;
        let model = predictor::calibrate(&input.processor, &input.device);
        let stats = predictor::summary(&export.graph, &model);
        self.trial = stats
            .cpu_ns
            .filter(|_| export.metadata.block == "derivative")
            .map(|expected| DerivativeTrial::new(expected, steps));
        serde_json::to_string(&serde_json::json!({
            "block":export.metadata.block, "precision":export.metadata.precision,
            "stats":stats,
        }))
        .map_err(|e| e.to_string())
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pub fn precompile(image: &[u8]) -> Result<Vec<u8>, String> {
        SimulationSession::precompile_image(image).map_err(|e| e.to_string())
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pub fn prepared(
        bytes: &[u8],
        digest: &[u8],
        entity: &str,
        preset: bool,
        links: usize,
        progress: Option<js_sys::Function>,
    ) -> Result<Player, String> {
        Self::load_prepared(bytes, digest, entity, preset, links, progress, false)
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pub fn prepared_for_plan(
        bytes: &[u8],
        digest: &[u8],
        entity: &str,
        preset: bool,
        links: usize,
        progress: Option<js_sys::Function>,
    ) -> Result<Player, String> {
        Self::load_prepared(bytes, digest, entity, preset, links, progress, true)
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    fn load_prepared(
        bytes: &[u8],
        digest: &[u8],
        entity: &str,
        preset: bool,
        links: usize,
        progress: Option<js_sys::Function>,
        planning: bool,
    ) -> Result<Player, String> {
        let (session, graph) = SimulationSession::from_precompiled_image_with_inspection(
            bytes,
            digest,
            move |stage| {
                if let Some(callback) = &progress {
                    let _ = callback.call1(&JsValue::UNDEFINED, &JsValue::from_str(stage));
                }
            },
            |model| planning.then(|| default_graph(model)),
        )
        .map_err(|e| e.to_string())?;
        let mut player = Self::connect(session, entity, preset, links)?;
        player.pending_plan = graph;
        Ok(player)
    }

    fn connect(
        session: SimulationSession,
        entity: &str,
        preset: bool,
        links: usize,
    ) -> Result<Player, String> {
        let mut panel = if entity.is_empty() {
            Panel::default()
        } else {
            Panel::for_entity(entity)?
        };
        panel.connect(session.input_names())?;
        let mut environment = crate::environment::Environment::default();
        environment.connect(session.input_names());
        let layout = panel.outputs(preset, links);
        let sea = crate::water::Sampler::new(layout.wake);
        let count = match layout.link_count_query() {
            Some(name) => session.get(name).map_err(|err| err.to_string())?,
            None => None,
        };
        let outputs = layout.for_inputs(count, session.input_names())?;
        let mut player = Self {
            #[cfg(all(feature = "browser", target_arch = "wasm32"))]
            trial: None,
            #[cfg(all(feature = "browser", target_arch = "wasm32"))]
            pending_plan: None,
            session,
            commands: inputs::Commands::default(),
            motion: super::Tachometers::default(),
            pacer: super::StepPacer::default(),
            panel,
            keys: Keyboard::default(),
            outputs,
            instruments: Vec::new(),
            position: None,
            circuit: None,
            scenery: Scenery::default(),
            ground_patch: None,
            water_contacts: WaterContacts::default(),
            environment,
            sea,
            component_loss: [0.; 7],
            damage_dirty: false,
            carried: Vec::new(),
            instances: Vec::new(),
            points: Vec::new(),
            terminal_pose: None,
            aftermath: 0.,
            status: String::new(),
        };
        let mut initial = player.values()?;
        player.instances = player.outputs.split_instances(&mut initial);
        player.points = player.outputs.split_paths(&mut initial)?;
        player.panel.initialize(&initial)?;
        Ok(player)
    }

    pub fn fly_circuit(&mut self, world: &str, runway: &str) -> Result<(), String> {
        if self.time() > 0.
            || !self
                .panel
                .readouts
                .iter()
                .any(|r| r.output_name == "hudHeading")
        {
            return Err("Select an aircraft before launch".into());
        }
        self.circuit = Some(crate::traffic::Circuit::new(world, runway)?);
        Ok(())
    }
    pub fn controller(&mut self, kind: &str, weights: &[f64]) -> Result<(), String> {
        self.circuit
            .as_mut()
            .ok_or("Select a circuit before setting its controller")?
            .configure(kind, weights)
    }
    pub fn follow(&mut self, reference: &[f64]) -> Result<(), String> {
        self.circuit
            .as_mut()
            .ok_or("Missing airborne pilot")?
            .follow(reference)
    }
    pub fn start_tracking(&mut self, reference: &[f64]) -> Result<(), String> {
        self.circuit
            .as_mut()
            .ok_or("Missing tracking pilot")?
            .exercise(reference)
    }
    pub fn tracking_action(&mut self, action: &[f64]) -> Result<(), String> {
        self.circuit
            .as_mut()
            .ok_or("Missing tracking pilot")?
            .apply(action)
    }
    pub fn tracking_sample(&self) -> Result<Vec<f64>, String> {
        let pilot = self.circuit.as_ref().ok_or("Missing tracking pilot")?;
        Ok(pilot.observation(|name| {
            self.panel
                .readouts
                .iter()
                .position(|r| r.output_name == name)
                .and_then(|slot| self.instruments.get(slot).copied())
                .unwrap_or_default()
        }))
    }
    pub fn phase(&self) -> String {
        self.circuit.as_ref().map_or("", |c| c.phase()).to_owned()
    }
    /// Add a second ECS Render system to this player's committed snapshot.
    /// Rows contain the local entity id and its resolved world pose.
    pub fn observe_carried(&mut self, count: usize) -> Result<(), String> {
        if count == 0 || count > 64 || !self.carried.is_empty() || self.session.time() > 0. {
            return Err("Expected one to 64 mounts before the first frame".into());
        }
        self.outputs.observe_carried(count);
        self.carried.resize(8 * count, 0.);
        Ok(())
    }
    pub fn path_points(&self) -> Vec<f32> {
        self.points.clone()
    }
    pub fn instances(&self) -> Vec<f64> {
        self.instances.clone()
    }
    pub fn carried(&self) -> Vec<f64> {
        self.carried.clone()
    }
    pub fn set_damage(&mut self, losses: &[f64]) -> Result<(), String> {
        if losses.len() != self.component_loss.len()
            || !losses.iter().all(|v| (0.0..=1.).contains(v))
        {
            return Err("Invalid component loss".into());
        }
        if losses != self.component_loss {
            self.component_loss.copy_from_slice(losses);
            self.damage_dirty = true;
        }
        Ok(())
    }
    pub fn terrain_sample(&mut self, values: &[f64]) -> Result<(), String> {
        if !values.iter().all(|x| x.is_finite()) {
            return Err("Nonfinite ground sample".into());
        }
        let patch = values.try_into().map_err(|_| "Expected a ground plane")?;
        if self.ground_patch.is_none()
            && !self
                .session
                .input_names()
                .iter()
                .any(|s| s == "groundPatch[1]")
        {
            return Err("This session has no streamed terrain provider".into());
        }
        self.ground_patch = Some(patch);
        Ok(())
    }

    pub fn stream_scenery(&mut self, values: &[f64]) -> Result<(), String> {
        let (rows, extra) = values.as_chunks::<7>();
        if !extra.is_empty() || self.ground_patch.is_none() {
            return Err("Expected complete obstacle rows and a streamed ground sample".into());
        }
        self.scenery.replace_rows(rows)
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
        let radius = if capacity > 0 {
            self.session
                .selected_values(&["sceneryRadius".into()])
                .map_err(|e| e.to_string())?[0]
        } else {
            None
        };
        self.scenery = Scenery::build(capacity, solids.iter().copied())?.with_radius(radius)?;
        Ok(())
    }
    pub fn mount_water(&mut self, values: &[f64]) -> Result<(), String> {
        if self.position.is_some() || self.water_contacts.connected() {
            return Err("Mount mapped water once before the first frame".into());
        }
        self.water_contacts =
            Shore::build(values)?.bind(self.session.input_names(), &mut self.outputs)?;
        Ok(())
    }
    pub fn water_surface(&mut self) -> Result<Vec<f32>, String> {
        let session = &self.session;
        Ok(self
            .sea
            .read(session.time(), self.position.unwrap_or_default(), |names| {
                session.selected_values(names).map_err(|e| e.to_string())
            })?
            .map(crate::water::Surface::packed)
            .unwrap_or_default())
    }
    pub fn active_solids(&self) -> usize {
        self.scenery.active_count()
    }
    pub fn active_boxes(&self) -> Vec<f64> {
        self.scenery.active().as_flattened().to_vec()
    }
    pub fn outputs(&self) -> Vec<String> {
        self.outputs.names.clone()
    }
    pub fn values(&self) -> Result<Vec<f64>, String> {
        let values = self
            .session
            .selected_values(&self.outputs.names)
            .map_err(|e| e.to_string())?;
        self.outputs.decode(values)
    }
    pub fn instrument_names(&self) -> Vec<String> {
        self.panel
            .readouts
            .iter()
            .map(|r| r.output_name.to_owned())
            .collect()
    }
    /// Raw values at the same committed point as the last returned pose.
    pub fn instruments(&self) -> Vec<f64> {
        self.instruments.clone()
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
    /// Presentation continues during a terminal hold. Solver time remains at contact.
    pub fn presentation_time(&self) -> f64 {
        self.time() + self.aftermath
    }
    pub fn awaiting_respawn(&self) -> bool {
        self.terminal_pose.is_some()
    }
    pub fn swept_links(&self) -> Vec<u32> {
        self.motion.slots()
    }
    pub fn instrument_detail(&self) -> String {
        self.panel.instrument_detail()
    }
    pub fn motor_detail(&self) -> String {
        self.motion.detail()
    }
    pub fn status(&self) -> String {
        self.status.clone()
    }
    pub fn key(&mut self, code: String, down: bool) {
        self.keys.event(code, down);
    }
    pub fn set_switch(&mut self, id: &str, on: bool) -> Result<(), String> {
        self.panel.set_switch(id, on)
    }
    pub fn axes(&mut self, axes: &[f32]) {
        self.keys.pad.set(axes);
    }
    pub fn set_environment(&mut self, east: f64, north: f64, sea_state: f64) {
        self.environment.update(east, north, sea_state);
    }
    pub fn place_point(&mut self, tool: usize, east: f64, north: f64) -> Result<(), String> {
        self.panel.place_point(tool, east, north)
    }
    pub fn set_level(&mut self, id: &str, value: f64) -> Result<(), String> {
        self.panel.set_level(id, value)
    }
    pub fn gauge_text(&self) -> Vec<String> {
        self.panel
            .gauges()
            .map(|g| {
                self.instruments
                    .get(g.index)
                    .map_or_else(String::new, |n| g.text(*n))
            })
            .collect()
    }
    pub fn display_values(&self) -> Vec<f64> {
        self.panel.display_values()
    }
    pub fn blur(&mut self) {
        self.panel.release_axes();
        self.keys = Keyboard::default();
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pub fn checking(&self) -> bool {
        self.trial.is_some()
    }

    #[cfg(all(feature = "browser", target_arch = "wasm32"))]
    pub fn check_result(&mut self) -> Option<String> {
        if self.trial.as_ref()?.remaining > 0 {
            return None;
        }
        let trial = self.trial.take()?;
        serde_json::to_string(&trial.result()).ok()
    }

    pub fn frame(&mut self, dt: f64) -> Result<Vec<f64>, String> {
        if !(0.0..=super::pacing::MAX_INTERVAL).contains(&dt) {
            return Err("Invalid interactive frame interval".into());
        }
        self.keys.pad.sample_for(&self.panel, dt);
        let reset = self.panel.update(&self.keys, dt);
        self.keys.advance();
        if !reset && let Some(pose) = &self.terminal_pose {
            self.aftermath += dt;
            let (message, expired) = self
                .panel
                .message(&self.instruments, self.presentation_time());
            if !expired {
                self.status = message;
                return Ok(pose.clone());
            }
        }
        if reset || self.terminal_pose.is_some() {
            if let Some(pilot) = &mut self.circuit {
                pilot.reset();
            }
            self.panel.reset();
            self.scenery.reset();
            self.water_contacts.reset();
            self.sea.reset();
            self.component_loss = [0.; 7];
            self.damage_dirty = false;
            self.commands = inputs::Commands::default();
            self.session.reset(0.).map_err(|e| e.to_string())?;
            self.terminal_pose = None;
            self.aftermath = 0.;
        } else if dt > 0. {
            let mut inputs = self.panel.inputs();
            self.environment.append(&mut inputs);
            let point = self
                .position
                .ok_or("Read the initial pose before stepping")?;
            if let Some(pilot) = &mut self.circuit {
                pilot.step(dt, point, &self.panel, &self.instruments, &mut inputs)?;
            }
            if let Some(patch) = self.ground_patch {
                for (i, x) in patch.into_iter().enumerate() {
                    inputs.push((format!("groundPatch[{}]", i + 1), x));
                }
            }
            self.scenery.update(point, &mut inputs)?;
            self.water_contacts.append(&mut inputs);
            if self.damage_dirty {
                for (i, value) in self.component_loss.iter().enumerate() {
                    inputs.push((format!("hitDamage[{}]", i + 1), *value));
                }
                self.damage_dirty = false;
            }
            self.commands
                .apply(inputs, |batch| self.session.set_inputs(batch))
                .map_err(|e| e.to_string())?;
            #[cfg(all(feature = "browser", target_arch = "wasm32"))]
            let result = match &mut self.trial {
                Some(trial) => trial.step(|| self.session.step(dt)),
                None => self.session.step(dt),
            };
            #[cfg(not(all(feature = "browser", target_arch = "wasm32")))]
            let result = self.session.step(dt);
            result.map_err(|e| e.to_string())?;
        }
        let mut rows = self.values()?;
        self.water_contacts.observe(&mut rows)?;
        if !self.carried.is_empty() {
            let base = rows.len() - self.carried.len();
            self.carried.copy_from_slice(&rows[base..]);
            rows.truncate(base);
        }
        self.instances = self.outputs.split_instances(&mut rows);
        self.points = self.outputs.split_paths(&mut rows)?;
        let frame = self.panel.sample(&rows)?;
        self.position = frame.pose.first_chunk().copied();
        self.motion
            .sample(&self.panel, frame.readouts, self.session.time());
        self.status = self.panel.message(frame.readouts, self.session.time()).0;
        let terminal = self.panel.respawn_at(frame.readouts).is_some();
        self.instruments.clear();
        self.instruments
            .extend(rows.drain(7..7 + self.panel.readouts.len()));
        self.panel.feedback(&mut self.instruments);
        if terminal {
            self.terminal_pose = Some(rows.clone());
        }
        Ok(rows)
    }
}

#[test]
fn rdd2_ocean_keys_and_mode_two_sticks_reach_the_same_session_inputs() {
    let mut panel = Panel::for_entity("Rdd2").unwrap();
    let mut keys = Keyboard::default();
    let sample = |panel: &mut Panel, keys: &mut Keyboard| {
        keys.pad.sample_for(panel, 0.04);
        panel.update(keys, 0.04);
        keys.advance();
        let values: BTreeMap<_, _> = panel.inputs().into_iter().collect();
        ["arm", "flightMode", "forward", "right", "climb", "yaw"].map(|id| values[id])
    };
    let press = |keys: &mut Keyboard, key: &str| {
        keys.event(key.into(), true);
        keys.event(key.into(), false);
    };
    press(&mut keys, "KeyC");
    press(&mut keys, "KeyE");
    assert_eq!(sample(&mut panel, &mut keys), [0.; 6]);
    keys.event("ShiftRight".into(), true);
    press(&mut keys, "KeyC");
    for code in ["KeyW", "KeyE", "KeyR", "KeyA"] {
        keys.event(code.into(), true);
    }
    assert_eq!(sample(&mut panel, &mut keys), [1., 0., 0.5, 0.5, 0.5, 1.]);
    assert!(panel.inputs().contains(&("cruise".into(), 1.)));
    keys.event("ShiftRight".into(), false);
    press(&mut keys, "KeyZ");
    assert_eq!(sample(&mut panel, &mut keys), [1., 1., 0.5, 0.5, 0.5, 0.5]);
    keys = Keyboard::default();
    for code in ["ArrowDown", "ArrowLeft", "KeyS", "KeyD", "PadUp"] {
        press(&mut keys, code);
    }
    assert_eq!(
        sample(&mut panel, &mut keys),
        [1., 2., -0.5, -0.5, -0.5, -0.5]
    );
    press(&mut keys, "PadUp");
    keys.pad.set(&[1., -1., 0.5, 1.]);
    let [armed, mode, pitch, roll, lift, yaw] = sample(&mut panel, &mut keys);
    assert_eq!([armed, mode, pitch, lift, yaw], [1., 0., -1., 1., -1.]);
    assert!((roll - 4. / 9.).abs() < 1e-9);
    keys.pad.set(&[-1., 1., -1., -1.]);
    assert_eq!(sample(&mut panel, &mut keys), [1., 0., 1., -1., -1., 1.]);
    keys.pad.set(&[0.; 4]);
    assert_eq!(sample(&mut panel, &mut keys), [1., 0., 0., 0., 0., 0.]);
    press(&mut keys, "PadStart");
    assert_eq!(sample(&mut panel, &mut keys), [0.; 6]);
}

#[test]
fn rapid_presses_advance_two_detents_even_between_frames() {
    let mut keys = Keyboard::default();
    let mut panel = Panel::for_entity("Hobie16").unwrap();
    for down in [true, true, false, true, false] {
        keys.event("Digit6".into(), down);
    }
    for expected in [1., 2., 2.] {
        panel.update(&keys, 0.02);
        keys.advance();
        let (_, count) = panel
            .inputs()
            .into_iter()
            .find(|(k, _)| k == "fleetSize")
            .unwrap();
        assert_eq!(count, expected);
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl Player {
    pub fn shortcuts(&self) -> Vec<crate::Shortcut> {
        self.panel.shortcuts()
    }
}

#[cfg(all(feature = "browser", target_arch = "wasm32"))]
#[wasm_bindgen]
impl Player {
    pub fn path_sets(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(self.outputs.paths())?)
    }
    pub fn render_groups(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(self.outputs.instances())?)
    }
    pub fn dashboard(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(&self.panel.instruments())?)
    }
    pub fn audio(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(self.panel.audio)?)
    }

    pub fn inputs(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(&self.panel.inputs())?)
    }

    /// Complete input frame accepted for the last step, before readout feedback.
    pub fn submitted_inputs(&self) -> Result<JsValue, JsValue> {
        Ok(serde_wasm_bindgen::to_value(&self.commands.previous)?)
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
