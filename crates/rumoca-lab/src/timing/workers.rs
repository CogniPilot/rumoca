//! Measure whole requests at the host boundary. A delayed read includes
//! queueing behind other workers, so use the fastest repeatable service time.
use rumoca_phase_schedule::dispatch::{self, Worker};
#[cfg(all(feature = "browser", target_arch = "wasm32"))]
use wasm_bindgen::prelude::*;

const WINDOW: usize = 16;

#[derive(Default, Clone)]
struct Samples {
    latency_ns: u64,
    rows: Vec<Worker>,
}

impl Samples {
    // If a blocking pipe slows down, its wait can mask every
    // other worker. Probe again before treating that delay as a new cost.
    fn masking(&self) -> bool {
        if self.latency_ns == 0 || self.rows.iter().all(|r| r.read_ns == 0) {
            return false;
        }
        let ns: Vec<_> = self.rows.iter().map(|r| r.service_ns).collect();
        rumoca_phase_schedule::hardware::check_prediction(self.latency_ns, &ns)
            .is_some_and(|d| d.warn && d.observed_ns > self.latency_ns)
    }

    fn finish(&mut self) -> Option<Worker> {
        let mut rows = std::mem::take(&mut self.rows);
        if rows.len() < WINDOW / 2 {
            return None;
        }
        let n = rows.len() as u64;
        rows.sort_unstable_by_key(|r| r.service_ns);
        Some(Worker {
            submit_ns: rows.iter().map(|r| r.submit_ns).sum::<u64>() / n,
            service_ns: rows[(rows.len() - 1) / 4].service_ns,
            read_ns: rows.iter().map(|r| r.read_ns).sum::<u64>() / n,
        })
    }
}

#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
pub struct WorkerSchedule {
    samples: Vec<Samples>,
    ticks: usize,
    warming: bool,
    dispatch: Vec<usize>,
    collect: Vec<usize>,
}

#[cfg_attr(all(feature = "browser", target_arch = "wasm32"), wasm_bindgen)]
impl WorkerSchedule {
    #[cfg_attr(
        all(feature = "browser", target_arch = "wasm32"),
        wasm_bindgen(constructor)
    )]
    pub fn new(count: usize) -> Self {
        Self {
            samples: vec![Samples::default(); count],
            ticks: 0,
            warming: true,
            dispatch: (0..count).collect(),
            collect: (0..count).collect(),
        }
    }

    pub fn reset(&mut self) {
        *self = Self::new(self.samples.len());
    }

    pub fn observe(&mut self, index: usize, dispatch_ms: f64, service_ms: f64, readback_ms: f64) {
        let Some(sample) = self.samples.get_mut(index) else {
            return;
        };
        if sample.rows.len() == WINDOW
            || service_ms == 0.
            || [dispatch_ms, service_ms, readback_ms]
                .iter()
                .any(|&t| !(0.0..60_000.).contains(&t))
        {
            return;
        }
        let ns = |ms: f64| (ms * 1e6).round() as u64;
        sample.rows.push(Worker {
            submit_ns: ns(dispatch_ms),
            service_ns: ns(service_ms),
            read_ns: ns(readback_ms),
        });
    }

    /// Browser messages arrive asynchronously. All timestamps use the
    /// coordinator clock, independent of the worker's time origin.
    pub fn reply(&mut self, index: usize, start: f64, sent: f64, received: f64) {
        self.observe(index, sent - start, received - sent, 0.);
    }

    /// Re-plan between complete batches. Inactive seats remain addressable
    /// so that their IDs and the order of state commits never change.
    pub fn update(&mut self) {
        self.ticks += 1;
        if self.ticks < WINDOW {
            return;
        }
        self.warming = !self.warming && self.samples.iter().any(Samples::masking);
        self.ticks = 0;
        let mut ids = Vec::new();
        let mut work = Vec::new();
        let mut idle = Vec::new();
        for (id, samples) in self.samples.iter_mut().enumerate() {
            if let Some(w) = samples.finish() {
                ids.push(id);
                work.push(w);
            } else {
                idle.push(id);
            }
        }
        if let Ok(plan) = dispatch::choose(&work) {
            for (&id, ns) in ids.iter().zip(plan.latency_ns) {
                self.samples[id].latency_ns = ns;
            }
            let expand = |order: Vec<usize>| {
                order
                    .into_iter()
                    .map(|i| ids[i])
                    .chain(idle.iter().copied())
                    .collect()
            };
            self.dispatch = expand(plan.dispatch);
            self.collect = expand(plan.collect);
        }
    }

    pub fn dispatch(&self) -> Vec<usize> {
        self.dispatch.clone()
    }

    pub fn collect(&self) -> Vec<usize> {
        // A slow first reply can mask every subsequent completion. During
        // warmup, give each pipe an opportunity to be read before the others.
        let mut order = self.collect.clone();
        if self.warming && !order.is_empty() {
            order.rotate_left(self.ticks % self.collect.len());
        }
        order
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_slow_first_worker_cannot_mask_fast_replies() {
        for slow in 0..4 {
            let mut schedule = WorkerSchedule::new(4);
            for tick in 0..WINDOW * 8 {
                let slow = if tick < WINDOW * 4 {
                    slow
                } else {
                    (slow + 1) % 4
                };
                let mut sent = [0.; 4];
                let mut now = 0.;
                for id in schedule.dispatch() {
                    now += 0.1;
                    sent[id] = now;
                }
                for id in schedule.collect() {
                    let service = if id == slow { 8. } else { 1. };
                    now = f64::max(now, sent[id] + service);
                    schedule.observe(id, 0.1, now - sent[id], 0.4);
                    now += 0.4;
                }
                schedule.update();
                if (WINDOW..4 * WINDOW).contains(&tick) || tick >= 6 * WINDOW {
                    assert!((now - 8.5).abs() < 1e-6, "seat {slow} at {tick}: {now} ms");
                }
            }
        }
    }

    #[test]
    fn asynchronous_and_blocking_batches_keep_their_seat_ids() {
        let mut order = WorkerSchedule::new(4);
        for tick in 0..WINDOW {
            order.reply(0, 10., 11., if tick == 3 { 999. } else { 15. });
            order.reply(1, 10., 11., f64::NAN);
            order.reply(2, 10., 11., 17.);
            order.reply(3, 10., 11., 25.);
            assert_eq!(order.dispatch(), [0, 1, 2, 3]);
            order.update();
        }
        assert_eq!(order.dispatch(), [3, 2, 0, 1]);
        order.reset();
        assert_eq!(order.dispatch(), [0, 1, 2, 3]);
        for _ in 0..WINDOW {
            order.observe(0, 1., 16., 1.);
            order.observe(1, 1., 3., 2.);
            order.observe(2, 1., 4., 1.);
            order.observe(3, 1., 2., 1.);
            order.update();
        }
        assert_eq!(order.dispatch()[0], 0);
        assert_eq!(order.collect().last(), Some(&0));
    }
}
