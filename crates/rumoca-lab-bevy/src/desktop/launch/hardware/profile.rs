//! Store primitive measurements separately from the optional end-to-end validation.
use super::{HARDWARE, Probe, compute};
use bevy::render::renderer::{RenderDevice, RenderQueue};
use rumoca_lab::earth::LampGrid;
use serde::{Deserialize, Serialize};
use std::{fs, io, io::Write, path::Path, time::Instant};

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub(super) struct Sample {
    pub host_ms: f64,
    pub ready_ms: f64,
}

impl Sample {
    const MISSING: Self = Self {
        host_ms: -1.,
        ready_ms: -1.,
    };

    fn valid(self) -> bool {
        self == Self::MISSING
            || self.host_ms.is_finite()
                && self.host_ms >= 0.
                && (self.ready_ms == -1.
                    || self.ready_ms.is_finite() && self.ready_ms >= self.host_ms)
    }

    fn plus(self, ms: f64) -> Self {
        Self {
            host_ms: ms + self.host_ms.max(0.),
            ready_ms: if self.ready_ms < 0. {
                -1.
            } else {
                ms + self.ready_ms
            },
        }
    }
}

impl From<Option<[f64; 2]>> for Sample {
    fn from(value: Option<[f64; 2]>) -> Self {
        value
            .map(|[host_ms, ready_ms]| Self { host_ms, ready_ms })
            .filter(|s| s.valid())
            .unwrap_or(Self::MISSING)
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub(super) struct Run {
    pub cpu: Sample,
    pub gpu: Sample,
}

impl Run {
    fn valid(&self) -> bool {
        self.cpu.valid() && self.gpu.valid() && self.cpu != Sample::MISSING
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub(super) struct Profile {
    pub key: String,
    pub processor: Vec<rumoca_lab::timing::processor::Sample>,
    pub device: Vec<compute::Observation>,
    pub validation: Option<Validation>,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub(super) struct Validation {
    pub day: Run,
    pub night: Run,
}

impl Profile {
    pub fn load(file: &Path, key: &str) -> Option<Self> {
        let profile: Self = toml::from_str(&fs::read_to_string(file).ok()?).ok()?;
        (profile.key == key
            && profile
                .validation
                .as_ref()
                .is_none_or(|v| v.day.valid() && v.night.valid()))
        .then_some(profile)
    }

    pub fn save(&self, file: &Path) -> io::Result<()> {
        Self::write(
            file,
            toml::to_string(self).map_err(io::Error::other)?.as_bytes(),
        )
    }

    pub fn export(&self, file: &Path, machine: &super::Inventory) -> io::Result<()> {
        let data = serde_json::json!({
            "host": { "system": machine.system, "cpu": machine.cpu, "topology": machine.topology, "gpu": machine.active },
            "processor": self.processor,
            "device": self.device,
        });
        Self::write(
            file,
            &serde_json::to_vec_pretty(&data).map_err(io::Error::other)?,
        )
    }

    fn write(file: &Path, bytes: &[u8]) -> io::Result<()> {
        let parent = file.parent().ok_or(io::ErrorKind::InvalidInput)?;
        fs::create_dir_all(parent)?;
        let mut scratch = tempfile::NamedTempFile::new_in(parent)?;
        scratch.write_all(bytes)?;
        scratch.persist(file)?;
        Ok(())
    }
}

fn median(mut samples: Vec<Sample>) -> Sample {
    // A failed transfer cannot be treated as a fast successful measurement.
    if samples.is_empty() || samples.contains(&Sample::MISSING) {
        return Sample::MISSING;
    }
    let middle = samples.len() / 2;
    samples.sort_unstable_by(|a, b| a.host_ms.total_cmp(&b.host_ms));
    let host_ms = samples[middle].host_ms;
    samples.sort_unstable_by(|a, b| a.ready_ms.total_cmp(&b.ready_ms));
    let ready_ms = if samples[0].ready_ms < 0. {
        -1.
    } else {
        samples[middle].ready_ms
    };
    Sample { host_ms, ready_ms }
}

fn sample_pairs(mut run: impl FnMut(bool) -> Sample) -> [Sample; 2] {
    // Warm both pipelines once. Alternate the first submitter between pairs.
    run(false);
    run(true);
    let mut cpu = Vec::with_capacity(HARDWARE.samples);
    let mut gpu = Vec::with_capacity(HARDWARE.samples);
    for index in 0..HARDWARE.samples {
        for graphics in [index % 2 == 1, index % 2 == 0] {
            let sample = run(graphics);
            if graphics {
                gpu.push(sample)
            } else {
                cpu.push(sample)
            }
        }
    }
    [median(cpu), median(gpu)]
}

pub(super) fn measure(
    key: String,
    device: Option<(RenderDevice, RenderQueue)>,
    validation: Option<&[u8]>,
) -> Profile {
    Profile {
        key,
        processor: rumoca_lab::timing::processor::measure(),
        device: compute::measure(device.clone()),
        validation: validation.and_then(|data| validate(device, data)),
    }
}

pub(super) fn validate(
    device: Option<(RenderDevice, RenderQueue)>,
    data: &[u8],
) -> Option<Validation> {
    let view = &HARDWARE.view;
    let mut grid = LampGrid::default();
    if data.is_empty() || !grid.install(data) {
        return None;
    }
    let mut probe = device.and_then(|(device, queue)| Probe::new(device, queue, data, view));
    let mut run = |view: &[f32; 25]| {
        let [cpu, gpu] = sample_pairs(|graphics| {
            if graphics {
                return Sample::from(probe.as_mut().and_then(|p| p.project(view)));
            }
            let start = Instant::now();
            let texels = grid.project(view);
            let compute = start.elapsed().as_secs_f64() * 1000.;
            Sample::from(probe.as_mut().and_then(|p| p.upload(texels))).plus(compute)
        });
        Run { cpu, gpu }
    };
    let mut day = *view;
    day[20] = HARDWARE.day_sun;
    Some(Validation {
        day: run(&day),
        night: run(view),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn one_warmup_per_route_then_independent_medians() {
        let mut count = [0; 2];
        let [cpu, gpu] = sample_pairs(|graphics| {
            let n = &mut count[usize::from(graphics)];
            *n += 1;
            let host = if *n == 1 {
                99.
            } else if graphics {
                0.3
            } else {
                1.4
            };
            Sample::from(Some([host, host + 0.2]))
        });
        assert_eq!(count, [HARDWARE.samples + 1; 2]);
        assert_eq!(cpu.host_ms, 1.4);
        assert_eq!(gpu.ready_ms, 0.5);
        assert_eq!(gpu.host_ms, 0.3);
    }

    #[test]
    fn disk_profile_only_applies_to_the_measured_hardware() {
        let temp = tempfile::tempdir().unwrap();
        let path = temp.path().join("calibration.toml");
        let sample = || Run {
            cpu: Sample::from(Some([0.05, 0.9])).plus(0.5),
            gpu: Sample::from(Some([0.1, 0.3])),
        };
        let mut p = Profile {
            key: "a".into(),
            processor: vec![],
            device: vec![],
            validation: Some(Validation {
                day: sample(),
                night: sample(),
            }),
        };
        assert_eq!(
            p.validation.as_ref().unwrap().day.cpu,
            Sample {
                host_ms: 0.55,
                ready_ms: 1.4
            }
        );
        p.save(&path).unwrap();
        let json = path.with_extension("json");
        p.export(&json, &super::super::Inventory::default())
            .unwrap();
        let export: serde_json::Value = serde_json::from_slice(&fs::read(json).unwrap()).unwrap();
        assert!(export["host"].is_object());
        assert!(export["processor"].is_array() && export["device"].is_array());
        assert!(export.get("validation").is_none());
        assert_eq!(Profile::load(&path, "a"), Some(p));
        assert!(Profile::load(&path, "b").is_none());
        p = Profile::load(&path, "a").unwrap();
        p.validation.as_mut().unwrap().day.gpu.ready_ms = 0.01;
        p.save(&path).unwrap();
        assert!(Profile::load(&path, "a").is_none());
    }

    #[test]
    fn host_only_measurement_never_claims_device_timings() {
        let p = validate(None, &[0; 20]).unwrap().night;
        assert!(p.cpu.host_ms >= 0.);
        assert_eq!(p.cpu.ready_ms, -1.);
        assert_eq!(p.gpu, Sample::MISSING);
        assert!(validate(None, &[]).is_none());
        assert!(validate(None, &[1; 19]).is_none());
    }
}
