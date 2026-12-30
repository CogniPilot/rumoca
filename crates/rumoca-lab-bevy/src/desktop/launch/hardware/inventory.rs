//! Local CPU topology and the graphics adapters exposed by the running renderer.
use super::HARDWARE as H;
use bevy::{
    render::{
        render_resource::{WgpuAdapterInfo, WgpuFeatures, WgpuLimits},
        renderer::{RenderAdapter, RenderInstance},
        settings::Backends,
    },
    tasks::block_on,
};
use rumoca_lab::timing::{
    host::{machine_features, platform, processors},
    processor::Sample,
};
use sha2::{Digest, Sha256};
use std::{env, fs, thread};

#[cfg(target_os = "macos")]
fn sysctl(key: &str) -> Option<String> {
    use sysctl::Sysctl;
    sysctl::Ctl::new(key).ok()?.value_string().ok()
}

fn fallback_name() -> String {
    #[cfg(target_os = "macos")]
    if let Some(name) = sysctl("machdep.cpu.brand_string") {
        return name;
    }
    env::var("PROCESSOR_IDENTIFIER").unwrap_or_else(|_| env::consts::ARCH.into())
}

fn memory() -> Option<f64> {
    #[cfg(target_os = "macos")]
    {
        return Some(sysctl("hw.memsize")?.parse::<f64>().ok()? / 1_073_741_824.);
    }
    #[cfg(not(target_os = "macos"))]
    {
        let file = fs::read_to_string("/proc/meminfo").ok()?;
        let kb = file.lines().find_map(|l| l.strip_prefix("MemTotal:"))?;
        Some(kb.split_whitespace().next()?.parse::<f64>().ok()? / 1_048_576.)
    }
}

#[derive(Default)]
pub(super) struct Inventory {
    pub cpu: String,
    pub topology: String,
    pub system: String,
    pub graphics: Vec<Graphics>,
    pub active: Option<String>,
    pub pages: Vec<Page>,
    measured_pages: usize,
}

pub(super) struct Page {
    pub title: String,
    pub content: String,
}

pub(super) fn size(bytes: usize) -> String {
    if bytes < 1024 {
        format!("{bytes} B")
    } else {
        format!("{} KiB", bytes / 1024)
    }
}

fn metric(sample: &Sample) -> String {
    format!("{:.3}/{:.3}", sample.ns, sample.p95_ns)
}

fn operation(sample: &Sample) -> String {
    let operation = match sample.kind.as_str() {
        "map" => format!("{} × {}", H.map, sample.depth),
        "matmul" => format!("{}² · {} {}", sample.side, H.tile, sample.tile),
        "sum" => H.ordered_sum.into(),
        "reduce" => H.tree_reduction.into(),
        name => name.into(),
    };
    format!(
        "{} · f{} · {} · {}",
        size(sample.bytes),
        sample.precision,
        operation,
        metric(sample)
    )
}

impl Inventory {
    pub fn identify(adapter: Option<&RenderAdapter>) -> Self {
        let source = fs::read_to_string("/proc/cpuinfo").unwrap_or_default();
        let mut inventory = Self::from_processors(&source);
        if let Some(a) = adapter {
            inventory.add_graphics(Graphics::new(a.get_info(), a.features(), a.limits()), true);
        }
        inventory
    }

    fn from_processors(source: &str) -> Self {
        let chips = processors(source);
        let threads: usize = chips.values().map(|p| p.threads).sum();
        let physical: usize = chips.values().map(|p| p.ids.len()).sum();
        let available = thread::available_parallelism().ok().map(usize::from);
        let logical = (threads > 0).then_some(threads).or(available);
        let cores = (physical > 0).then_some(physical);
        #[cfg(target_os = "windows")]
        let cores = cores.or_else(|| Some(num_cpus::get_physical()));
        #[cfg(target_os = "macos")]
        let (logical, cores) = (
            sysctl("hw.logicalcpu")
                .and_then(|s| s.parse().ok())
                .or(logical),
            sysctl("hw.physicalcpu")
                .and_then(|s| s.parse().ok())
                .or(cores),
        );
        let mut parts = Vec::new();
        if let Some(n) = cores {
            parts.push(format!("{} {n}", H.cores));
        }
        if let Some(n) = logical {
            parts.push(format!("{} {n}", H.threads));
        }
        if let Some(n) = available.filter(|n| Some(*n) != logical) {
            parts.push(format!("{} {n}", H.active));
        }
        let name = match chips.values().next() {
            None => fallback_name(),
            Some(p) if chips.len() == 1 => p.name.clone(),
            Some(p) => format!("{} · {} × {}", p.name, chips.len(), H.processor),
        };
        let mut inventory = Self {
            cpu: name,
            topology: parts.join("  ·  "),
            system: platform(),
            ..Self::default()
        };
        let mut lines = vec![inventory.system.clone(), inventory.topology.clone()];
        if let Some(gib) = memory() {
            lines.push(format!("{}  {gib:.1} GiB", H.memory));
        }
        lines.push(format!("{}  {}", H.features, machine_features().join(" ")));
        inventory.push(&inventory.cpu.clone(), lines);
        for (id, cpu) in chips {
            let flags: Vec<_> = cpu.flags.into_iter().collect();
            let title = format!("{} {id} · {}", H.processor, cpu.name);
            inventory.push(
                &title,
                vec![format!(
                    "{} {}  ·  {} {}",
                    H.threads,
                    cpu.threads,
                    H.features,
                    flags.join(" ")
                )],
            );
        }
        inventory
    }

    fn push(&mut self, title: &str, lines: Vec<String>) {
        let mut text = Vec::<String>::new();
        for value in lines {
            let mut line = String::new();
            for word in value.split_whitespace() {
                if !line.is_empty() && line.len() + word.len() > 66 {
                    text.push(std::mem::take(&mut line));
                }
                if !line.is_empty() {
                    line.push(' ');
                }
                line.push_str(word);
            }
            if !line.is_empty() {
                text.push(line);
            }
        }
        self.pages.extend(text.chunks(14).map(|rows| Page {
            title: title.to_owned(),
            content: rows.join("\n"),
        }));
    }

    fn add_graphics(&mut self, gpu: Graphics, active: bool) {
        if active {
            self.active = Some(gpu.name.clone());
        }
        let title = if active {
            format!("{} · {}", H.active, gpu.name)
        } else {
            gpu.name.clone()
        };
        self.push(&title, gpu.info.clone());
        self.graphics.push(gpu);
    }

    pub fn measurements(&mut self, profile: Option<&super::Profile>) {
        self.pages.truncate(self.pages.len() - self.measured_pages);
        self.measured_pages = 0;
        let Some(profile) = profile else { return };
        let start = self.pages.len();
        let mut memory = vec![format!(
            "{} · {} · {} · {}",
            H.working_set, H.sequential, H.stride, H.chase
        )];
        for row in profile
            .processor
            .chunks_exact(3)
            .take_while(|rows| rows[0].kind == "stream")
        {
            memory.push(format!(
                "{} · {} · {} · {}",
                size(row[0].bytes),
                metric(&row[0]),
                metric(&row[1]),
                metric(&row[2])
            ));
        }
        self.push(
            &format!("{} · {} · p50/p95", H.cpu_title, H.memory_time),
            memory,
        );
        let mut arithmetic = vec![format!(
            "{} · {} · {} · p50 / {}",
            H.working_set, H.precision, H.steps, H.jitter
        )];
        let mut products = vec![];
        for sample in &profile.processor {
            match sample.kind.as_str() {
                "stream" | "stride" | "chase" => {}
                "matmul" => products.push(operation(sample)),
                _ => arithmetic.push(operation(sample)),
            }
        }
        self.push(&format!("{} · p50/p95", H.operations), arithmetic);
        self.push(&format!("{} · ns/MAC · p50/p95", H.matmul), products);
        self.push(H.how, vec![H.help.into(), H.model_info.into()]);
        self.push(H.gpu_title, super::compute::details(&profile.device));
        self.measured_pages = self.pages.len() - start;
    }

    pub fn evaluation(&mut self, rows: Vec<String>) {
        let start = self.pages.len();
        self.push(H.model_fit, rows);
        self.measured_pages += self.pages.len() - start;
    }

    pub fn extend(&mut self, others: Vec<Graphics>) {
        let measured = self.pages.split_off(self.pages.len() - self.measured_pages);
        for gpu in others {
            if !self.graphics.iter().any(|g| g.signature == gpu.signature) {
                self.add_graphics(gpu, false);
            }
        }
        self.pages.extend(measured);
    }

    pub fn key(&self) -> String {
        // Only the fingerprint and timings are persisted, never a hardware inventory.
        let mut hash = Sha256::new();
        for s in [&self.system, &self.cpu, &self.topology] {
            hash.update(s.as_bytes());
            hash.update([0]);
        }
        if let Some(gpu) = self.graphics.first() {
            hash.update(gpu.signature.as_bytes());
            hash.update(gpu.info.join("\n").as_bytes());
        }
        hash.update(b"processor-device-v3");
        hash.update(H.source.as_bytes());
        hash.update(H.samples.to_le_bytes());
        for value in H.view.into_iter().chain([H.day_sun, H.cutoff_sun]) {
            hash.update(value.to_le_bytes());
        }
        format!("{:x}", hash.finalize())
    }
}

pub(super) struct Graphics {
    pub name: String,
    signature: String,
    info: Vec<String>,
}

impl Graphics {
    fn new(a: WgpuAdapterInfo, features: WgpuFeatures, limits: WgpuLimits) -> Self {
        let bus = a.device_pci_bus_id;
        let device = format!(
            "{:?} · {:?} · {:04x}:{:04x} {bus}",
            a.backend, a.device_type, a.vendor, a.device
        );
        let flags: Vec<_> = features.iter_names().map(|(n, _)| n).collect();
        let info = vec![
            format!("{}  {device}", H.device),
            format!("{}  {} {}", H.driver, a.driver, a.driver_info),
            format!(
                "{}  maxTextureDimension2D {} · maxBindGroups {}",
                H.limits, limits.max_texture_dimension_2d, limits.max_bind_groups
            ),
            format!(
                "maxBufferSize {} MiB · maxStorageBufferBindingSize {} MiB",
                limits.max_buffer_size >> 20,
                limits.max_storage_buffer_binding_size >> 20
            ),
            format!(
                "maxComputeInvocationsPerWorkgroup {} · subgroup {}–{}",
                limits.max_compute_invocations_per_workgroup,
                a.subgroup_min_size,
                a.subgroup_max_size
            ),
            format!(
                "maxComputeWorkgroupSize {} × {} × {}",
                limits.max_compute_workgroup_size_x,
                limits.max_compute_workgroup_size_y,
                limits.max_compute_workgroup_size_z
            ),
            format!("{}  {}", H.features, flags.join(" ")),
        ];
        Self {
            signature: format!("{} {device}", a.name),
            name: a.name,
            info,
        }
    }
}

pub(super) fn enumerate(instance: &RenderInstance) -> Vec<Graphics> {
    block_on(instance.enumerate_adapters(Backends::all()))
        .into_iter()
        .map(|a| Graphics::new(a.get_info(), a.features(), a.limits()))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sockets_count_unique_physical_cores_and_keep_distinct_models() {
        let cpu = |i, socket, core| {
            format!(
                "processor: {i}\nphysical id: {socket}\ncore id: {core}\nmodel name: Chip-{socket}\nflags: a b c\n\n"
            )
        };
        let chips = processors(&[cpu(0, 0, 0), cpu(1, 0, 0), cpu(2, 0, 1), cpu(3, 1, 0)].concat());
        assert_eq!(chips.len(), 2);
        assert_eq!(chips["0"].ids.len(), 2);
        assert_eq!(chips["0"].threads, 3);
        assert_eq!(chips["1"].name, "Chip-1");
        assert_eq!(chips["1"].flags.len(), 3);
    }

    #[test]
    fn details_are_paged_and_missing_information_is_not_invented() {
        let mut machine = Inventory::from_processors("");
        assert!(!machine.pages.is_empty());
        assert!(machine.graphics.is_empty());
        machine.push("test", vec!["SSE2".repeat(2); 31]);
        assert!(
            machine
                .pages
                .iter()
                .all(|p| p.content.lines().count() <= 14)
        );
    }
}
