//! Retain the clock samples used by the Modelica presentation meter.
#[cfg(target_arch = "wasm32")]
use wasm_bindgen::prelude::*;

#[allow(dead_code, non_snake_case, unused_variables)]
mod rate {
    include!(concat!(env!("OUT_DIR"), "/crates/rumoca-lab/src/scene/generated/frame_rate.rs"));
}

#[derive(Default)]
#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
pub struct FrameMeter {
    start: Option<f64>,
    previous: Option<f64>,
    displayed: Option<f64>,
    counts: [f64; 3],
}

#[cfg_attr(target_arch = "wasm32", wasm_bindgen)]
impl FrameMeter {
    #[cfg_attr(target_arch = "wasm32", wasm_bindgen(constructor))]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn sample(
        &mut self,
        now: f64,
        time: f64,
        rendered: bool,
    ) -> Result<Option<Vec<f64>>, String> {
        let time = time.is_finite().then_some(time);
        let mut y = [0.; rate::Y_LEN];
        let inputs = [
            now - self.start.unwrap_or(now),
            self.previous.unwrap_or_default(),
            time.unwrap_or_default(),
            self.displayed.unwrap_or_default(),
            self.counts[0],
            self.counts[1],
            self.counts[2],
            f64::from(rendered),
            f64::from(self.start.is_some()),
            f64::from(self.previous.is_some() && time.is_some()),
            f64::from(self.displayed.is_some() && time.is_some()),
        ];
        rate::refresh_algebraics(0., &mut y, &inputs).map_err(|_| "FrameRate evaluation failed")?;
        let read = |key| y[rate::y_slot(key).expect("FrameRate output")];
        self.start.get_or_insert(now);
        if let Some(time) = time {
            self.previous = Some(time);
            if rendered {
                self.displayed = Some(time);
            }
        }
        if read("ready") == 0. {
            self.counts = ["frames", "states", "simulation"].map(read);
            return Ok(None);
        }
        self.start = Some(now);
        self.counts = [0.; 3];
        Ok(Some(["fps", "stateRate", "pace"].map(read).to_vec()))
    }
}

#[test]
fn hidden_ticks_only_advance_the_simulation_clock() {
    let mut meter = FrameMeter::new();
    for (wall, time, submitted) in [
        (0., 52., true),
        (100., 52.5, false),
        (250., 52.5, true),
        (500., 0., true),
        (750., 0.5, true),
    ] {
        assert!(meter.sample(wall, time, submitted).unwrap().is_none());
    }
    assert_eq!(
        meter.sample(1000., 0.5, true).unwrap(),
        Some(vec![4., 2., 1.])
    );
}
