//! Inspect exact local placements in a worker before the CPU sessions start.
//! The estimate is for one checked expression block per seat, never a frame.
use super::{Catalog, HARDWARE as H, Picker, Profile};
use crate::launch::{
    options::Host,
    prepared::{Image, Manifest},
};
use rumoca_lab::actions::Id;
use rumoca_lab::timing::{
    predictor::{self, Summary},
    solve::{Export, Selection},
};
use rumoca_sim::SimulationSession;
use std::{
    io,
    sync::{Arc, OnceLock},
    thread::JoinHandle,
};

#[derive(Clone)]
struct Input {
    name: String,
    source: Manifest,
}

impl Input {
    fn selected(p: &Picker, c: &Catalog) -> Result<Vec<Self>, String> {
        if p.formation.is_some() {
            return p
                .lineup(c)?
                .into_iter()
                .map(|flight| {
                    Ok(Self {
                        name: flight.point.label.clone(),
                        source: Manifest::for_launch(
                            c,
                            p,
                            flight.point,
                            &flight.binding,
                            flight.fidelity,
                        )
                        .map_err(|e| e.to_string())?,
                    })
                })
                .collect();
        }
        let world = &c.worlds[p.world];
        let point = &world.spawn_points[p.point];
        let base = world
            .bindings
            .get(&c.entities[p.entity].id)
            .ok_or(H.unavailable)?;
        let fidelity = p.selected_fidelity(c);
        let selected = fidelity.map(|f| f.binding(base));
        Ok(vec![Self {
            name: point.label.clone(),
            source: Manifest::for_launch(c, p, point, selected.as_ref().unwrap_or(base), fidelity)
                .map_err(|e| e.to_string())?,
        }])
    }
}

type Readings = Arc<OnceLock<Vec<u64>>>;

pub(in crate::launch) struct Watch {
    result: Readings,
    warmup: usize,
    remaining: usize,
    samples: Vec<u64>,
}

impl Watch {
    pub(in crate::launch) fn enabled(&self) -> bool {
        self.warmup == 0 && self.remaining > 0
    }

    pub(in crate::launch) fn completed_step(&mut self, samples: &[u64]) {
        if self.warmup > 0 {
            self.warmup -= 1;
        } else if self.remaining > 0 {
            self.samples.extend_from_slice(samples);
            self.remaining -= 1;
            if self.remaining == 0 {
                let _ = self.result.set(std::mem::take(&mut self.samples));
            }
        }
    }
}

struct Estimate {
    job: Input,
    samples: Readings,
    block: String,
    precision: u32,
    summary: Summary,
}

impl super::Setup {
    pub(in crate::launch) fn report(&self, id: Id) -> Option<String> {
        if !self.optimized || self.busy() {
            return None;
        }
        if id == Id::Mismatch {
            return self.warning().then(|| id.caption(false));
        }
        let result = self.forecast.result.as_ref()?;
        let rows = result
            .estimates
            .iter()
            .filter_map(|e| e.output(id))
            .collect::<Vec<_>>();
        (!rows.is_empty()).then(|| rows.join("\n"))
    }
}

impl Estimate {
    fn expected(&self) -> Option<u64> {
        (self.block == "derivative")
            .then_some(self.summary.cpu_ns)
            .flatten()
            .filter(|&ns| ns > 0)
    }

    fn check(&self) -> Option<predictor::Check> {
        predictor::check_prediction(self.expected()?, self.samples.get()?)
    }

    fn output(&self, id: Id) -> Option<String> {
        let s = &self.summary;
        let row = match id {
            Id::Deployment => {
                let mut text = id
                    .caption(false)
                    .replace("{covered}", &s.covered.to_string())
                    .replace("{total}", &s.total.to_string());
                if let (Some(ns), Some(transfer)) = (s.median_ns, s.transfers_ns) {
                    text.push('\n');
                    text.push_str(
                        &id.caption(true)
                            .replace("{cpu_nodes}", &s.cpu_nodes.to_string())
                            .replace("{gpu_nodes}", &s.gpu_nodes.to_string())
                            .replace("{median_ns}", &ns.to_string())
                            .replace("{transfers_ns}", &transfer.to_string()),
                    );
                }
                text
            }
            Id::Execution => id
                .caption(false)
                .replace("{cpu_ns}", &self.expected()?.to_string())
                .replace("{observed_ns}", &self.check()?.observed_ns.to_string()),
            _ => return None,
        };
        Some(format!("{} · {} · {row}", self.job.name, self.block))
    }

    fn comparison(&self) -> Option<String> {
        let check = self.check()?;
        Some(format!(
            "{} · {} {} · {} {} ({:+.0}%)",
            self.job.name,
            H.expected,
            time(self.expected()?),
            H.observed,
            time(check.observed_ns),
            100. * check.relative_error
        ))
    }

    fn watch(&self) -> Option<Watch> {
        self.expected()?;
        self.samples.get().is_none().then(|| Watch {
            result: self.samples.clone(),
            warmup: H.samples,
            remaining: H.samples,
            samples: vec![],
        })
    }
}

#[derive(Default)]
struct Plan {
    images: Vec<(Manifest, Image)>,
    estimates: Vec<Estimate>,
    seats: usize,
}

fn inspect(image: &Image) -> Result<Export, String> {
    let bytes = image.bytes().map_err(|e| e.to_string())?;
    SimulationSession::inspect_model(&bytes, |model| {
        Export::from_model(model, &Selection::default())
    })
    .map_err(|e| e.to_string())?
}

impl Plan {
    fn start(
        host: Host,
        jobs: Vec<Input>,
        profile: &Profile,
        mut previous: Self,
    ) -> io::Result<JoinHandle<Self>> {
        let processor = profile.processor.clone();
        let device = profile.device.clone();
        std::thread::Builder::new()
            .name("solve-graph".into())
            .stack_size(16 << 20)
            .spawn(move || {
                let model = predictor::calibrate(&processor, &device);
                let mut plan = Self {
                    seats: jobs.len(),
                    ..Default::default()
                };
                for job in jobs {
                    let image = match previous
                        .images
                        .iter()
                        .position(|(placement, _)| placement.matches(&job.source))
                        .map(|index| previous.images.swap_remove(index).1)
                        .map_or_else(|| Image::for_plan(&host, &job.source), Ok)
                    {
                        Ok(image) => image,
                        Err(error) => {
                            bevy::log::warn!("Cannot inspect placement {}: {error}", job.name);
                            continue;
                        }
                    };
                    match inspect(&image) {
                        Ok(export) => plan.estimates.push(Estimate {
                            samples: previous
                                .estimates
                                .iter()
                                .find(|r| r.job.source.matches(&job.source))
                                .map(|r| r.samples.clone())
                                .unwrap_or_default(),
                            job: job.clone(),
                            block: export.metadata.block,
                            precision: export.metadata.precision,
                            summary: predictor::summary(&export.graph, &model),
                        }),
                        Err(error) => {
                            bevy::log::warn!("Cannot project Solve block {}: {error}", job.name)
                        }
                    }
                    plan.images.push((job.source, image));
                }
                plan
            })
    }

    fn summary(&self) -> String {
        let total: usize = self.estimates.iter().map(|e| e.summary.total).sum();
        let covered: usize = self.estimates.iter().map(|e| e.summary.covered).sum();
        if total == 0 {
            return format!("{} · {}", H.graph, H.unavailable);
        }
        let mut text = format!(
            "{} {}/{} · {} {covered}/{total}",
            H.graph,
            self.estimates.len(),
            self.seats,
            H.coverage
        );
        if self.seats == 1
            && let Some(first) = self.estimates.first()
            && let Some(ns) = first.summary.median_ns
        {
            text.push_str(&format!("\n{} · {} {}", first.block, H.estimate, time(ns)));
        }
        if let Some(row) = self
            .estimates
            .iter()
            .find(|r| r.check().is_some_and(|c| c.warn))
            .or_else(|| self.estimates.iter().find(|r| r.check().is_some()))
        {
            if let Some(comp) = row.comparison() {
                text.push('\n');
                text.push_str(&comp);
            }
        }
        text
    }

    fn details(&self) -> Vec<String> {
        let mut lines = vec![H.native_plan.to_owned(), self.summary()];
        for row in &self.estimates {
            let s = &row.summary;
            lines.push(format!(
                "{} · {} · f{} · {} {}/{}",
                row.job.name, row.block, row.precision, H.coverage, s.covered, s.total
            ));
            if let Some(ns) = s.median_ns {
                let transfer = s
                    .transfers_ns
                    .map(time)
                    .unwrap_or_else(|| H.unavailable.into());
                lines.push(format!(
                    "{} · {} {} / {} {}",
                    H.deploy, H.processor, s.cpu_nodes, H.graphics, s.gpu_nodes
                ));
                lines.push(format!(
                    "{} {} · {} {}",
                    H.slice,
                    time(ns),
                    H.transfer,
                    transfer
                ));
            } else {
                lines.push(format!("{} · {}", H.estimate, H.unavailable));
            }
            if let Some(comp) = row.comparison() {
                lines.push(comp);
            }
        }
        lines
    }
}

fn time(ns: u64) -> String {
    if ns < 1000 {
        format!("{ns} ns")
    } else if ns < 1_000_000 {
        format!("{:.2} µs", ns as f64 / 1e3)
    } else {
        format!("{:.3} {}", ns as f64 / 1e6, H.units)
    }
}

#[derive(Default)]
pub(super) struct Forecast {
    queue: Option<Vec<Input>>,
    worker: Option<JoinHandle<Plan>>,
    result: Option<Plan>,
    received: usize,
}

impl Picker {
    pub(in crate::launch) fn request_estimate(&mut self, c: &Catalog) {
        let queue = Input::selected(self, c)
            .map_err(|e| bevy::log::warn!("Cannot inspect selection: {e}"))
            .ok();
        self.hardware.forecast = Forecast {
            queue,
            ..Default::default()
        };
    }
}

impl Forecast {
    pub fn busy(&self) -> bool {
        self.queue.is_some() || self.worker.is_some()
    }

    pub fn watch(&self, source: &Manifest) -> Option<Watch> {
        self.result
            .as_ref()?
            .estimates
            .iter()
            .find(|r| r.job.source.matches(source))?
            .watch()
    }

    pub fn differences(&self) -> bool {
        self.result.as_ref().is_some_and(|p| {
            p.estimates
                .iter()
                .any(|r| r.check().is_some_and(|c| c.warn))
        })
    }

    pub fn changed(&mut self) -> bool {
        let Some(result) = self.result.as_ref() else {
            return false;
        };
        let count = result
            .estimates
            .iter()
            .filter(|r| r.samples.get().is_some())
            .count();
        count != std::mem::replace(&mut self.received, count)
    }

    pub fn reprice(&mut self) {
        if let Some(previous) = &self.result {
            self.queue = Some(previous.estimates.iter().map(|r| r.job.clone()).collect());
        }
    }

    pub fn image(&self, source: &Manifest) -> Option<&Image> {
        self.result
            .as_ref()?
            .images
            .iter()
            .find(|(placement, _)| placement.matches(source))
            .map(|(_, image)| image)
    }

    pub fn details(&self) -> Option<Vec<String>> {
        self.result.as_ref().map(Plan::details)
    }

    pub fn summary(&self) -> Option<String> {
        self.result.as_ref().map(Plan::summary)
    }

    pub fn poll(&mut self, host: &Host, profile: Option<&Profile>) -> Option<Vec<String>> {
        if let Some(jobs) = self.queue.take() {
            let profile = profile?;
            self.worker = Plan::start(
                host.clone(),
                jobs,
                profile,
                self.result.take().unwrap_or_default(),
            )
            .map_err(|e| bevy::log::warn!("Cannot start Solve projection: {e}"))
            .ok();
        }
        if !self.worker.as_ref().is_some_and(JoinHandle::is_finished) {
            return None;
        }
        self.result = self.worker.take()?.join().ok();
        self.result.as_ref().map(Plan::details)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn incomplete_blocks_have_coverage_but_no_subtotal() {
        let mut plan = Plan {
            seats: 1,
            ..Default::default()
        };
        plan.estimates.push(Estimate {
            job: Input {
                name: "Seat A".into(),
                source: Manifest::default(),
            },
            samples: Default::default(),
            block: "derivative".into(),
            precision: 64,
            summary: Summary {
                covered: 2,
                total: 3,
                cpu_ns: None,
                cpu_nodes: 0,
                gpu_nodes: 0,
                median_ns: None,
                transfers_ns: None,
            },
        });
        let estimate = &plan.estimates[0];
        let coverage = estimate.output(Id::Deployment).unwrap();
        assert!(coverage.contains("2/3") && !coverage.contains('{'));
        assert!(estimate.output(Id::Execution).is_none());
        assert!(plan.summary().contains("2/3"));
        assert!(!plan.summary().contains(H.estimate));
        assert!(plan.details().last().unwrap().contains(H.unavailable));
        let summary = &mut plan.estimates[0].summary;
        summary.covered = 3;
        summary.median_ns = Some(1234);
        summary.transfers_ns = Some(0);
        assert!(plan.summary().contains("1.23 µs"));
        assert!(plan.details().last().unwrap().contains("0 ns"));
        let row = &mut plan.estimates[0];
        assert!(row.watch().is_none());
        row.summary.cpu_ns = Some(1000);
        let mut watch = row.watch().unwrap();
        for _ in 0..H.samples {
            assert!(!watch.enabled());
            watch.completed_step(&[1]);
        }
        for _ in 0..H.samples {
            assert!(watch.enabled());
            watch.completed_step(&[2100]);
        }
        assert!(!watch.enabled());
        assert!(row.check().unwrap().warn);
        assert_eq!(row.check().unwrap().observed_ns, 2100);
        let text = row.output(Id::Execution).unwrap();
        assert!(text.contains("1000") && text.contains("2100") && !text.contains('{'));
        let plan_text = row.output(Id::Deployment).unwrap();
        assert!(plan_text.contains("1234") && !plan_text.contains('{'));
        row.block = "implicit".into();
        assert!(row.check().is_none());
        assert!(row.output(Id::Execution).is_none());
        let mut setup = super::super::Setup::default();
        setup.forecast.result = Some(plan);
        assert!(setup.report(Id::Deployment).is_none());
        setup.optimized = true;
        assert!(setup.report(Id::Deployment).is_some());
        assert!(setup.report(Id::Mismatch).is_none());
    }
}
