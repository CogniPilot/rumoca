//! The solver owns simulation time. The UI only ever waits for a short mailbox swap.
use crate::{Shortcut, actions::Phase, timing::{Measurement, Work}};
use serde::{Deserialize, Serialize};
use std::{sync::{Arc, Mutex}, time::Duration};

#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum Command {
    Speed { speed: f64 },
    Key { code: String, down: bool },
    Reset { reset: bool },
    Blur { blur: bool },
}

#[derive(Default, Deserialize)]
pub(super) struct Controls {
    pub keys: Vec<String>,
    pub shortcuts: Vec<Shortcut>,
}

#[derive(Default, Deserialize)]
pub(super) struct Frame {
    pub poses: Vec<f64>,
    pub time: f64,
    pub status: String,
    pub swept: Vec<u32>,
}

impl Frame {
    pub fn point(&self) -> Option<[f32; 2]> {
        let [e, n, ..] = self.poses.as_slice() else { return None };
        Some([*e as f32, *n as f32])
    }

    pub fn forward(&self) -> Option<[f32; 2]> {
        let [_, _, _, w, x, y, z, ..] = self.poses.as_slice() else { return None };
        Some([(1. - 2. * (y*y + z*z)) as f32, (2. * (x*y + w*z)) as f32])
    }
}

#[derive(Default)]
pub(super) struct Updates {
    pub charts: Vec<(&'static str, Vec<u8>)>,
    pub controls: Option<Controls>,
    pub detail: Option<String>,
    pub motors: Option<String>,
    pub frame: Option<Frame>,
    pub phase: Option<String>,
    pub error: Option<String>,
    pub samples: Vec<Measurement>,
}

impl Updates {
    pub fn sample(&mut self, solve: Duration, budget: Duration) {
        if self.samples.len() >= 512 || budget.is_zero() {
            return;
        }
        let mut work = Work::default();
        work.record(Phase::Solve, solve);
        self.samples.push(Measurement::job(work, budget));
    }
}

#[derive(Clone, Default)]
pub(super) struct Inbox(Arc<Mutex<Updates>>);

impl Inbox {
    pub fn write(&self) -> std::sync::MutexGuard<'_, Updates> {
        self.0.lock().unwrap_or_else(|poison| poison.into_inner())
    }

    pub fn read(&self) -> Updates {
        std::mem::take(&mut *self.write())
    }

    pub fn fail(&self, message: String) {
        self.write().error = Some(message);
    }
}
