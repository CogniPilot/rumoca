//! Native capabilities are descriptive. Only completed measurements train a fit.
use crate::timing::host::{machine_features, platform, processors};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet},
    env, fs,
    path::Path,
    thread,
};

#[derive(Serialize, Deserialize)]
pub(super) struct Host {
    pub system: String,
    pub processors: Vec<Processor>,
    pub available_threads: Option<usize>,
    pub features: Vec<String>,
    pub caches: Vec<Cache>,
    pub graphics: Vec<Graphics>,
}

#[derive(Serialize, Deserialize)]
pub(super) struct Processor {
    pub name: String,
    pub cores: Option<usize>,
    pub threads: Option<usize>,
}

#[derive(Serialize, Deserialize)]
pub(super) struct Cache {
    pub level: usize,
    pub kind: String,
    pub bytes: usize,
    pub line_bytes: usize,
    pub instances: usize,
}

#[derive(Serialize, Deserialize)]
pub(super) struct Graphics {
    pub name: String,
    pub vendor_id: u32,
    pub device_id: u32,
    pub driver: Option<String>,
    pub backend: Option<String>,
    pub device_type: Option<String>,
}

impl Host {
    pub fn read() -> Self {
        let info = fs::read_to_string("/proc/cpuinfo").unwrap_or_default();
        Self {
            system: platform(),
            processors: packages(&info),
            available_threads: thread::available_parallelism().ok().map(usize::from),
            features: machine_features().into_iter().map(str::to_owned).collect(),
            caches: caches(Path::new("/sys/devices/system/cpu")),
            graphics: adapters(),
        }
    }
}

fn packages(info: &str) -> Vec<Processor> {
    let mut entries: Vec<_> = processors(info)
        .into_values()
        .map(|p| Processor {
            name: p.name,
            cores: (!p.ids.is_empty()).then_some(p.ids.len()),
            threads: Some(p.threads),
        })
        .collect();
    if entries.is_empty() {
        entries.push(Processor {
            name: env::var("PROCESSOR_IDENTIFIER").unwrap_or_else(|_| env::consts::ARCH.into()),
            cores: None,
            threads: None,
        });
    }
    entries
}

fn field(root: &Path, key: &str) -> Option<String> {
    let text = fs::read_to_string(root.join(key)).ok()?;
    let text = text.trim();
    (!text.is_empty()).then(|| text.to_owned())
}

fn cache_size(size: &str) -> Option<usize> {
    for (unit, bytes) in [("K", 1 << 10), ("M", 1 << 20), ("G", 1 << 30), ("", 1)] {
        if let Some(n) = size.strip_suffix(unit) {
            return n.parse::<usize>().ok()?.checked_mul(bytes);
        }
    }
    None
}

fn cache(index: &Path) -> Option<(Cache, String)> {
    let entry = Cache {
        level: field(index, "level")?.parse().ok()?,
        kind: field(index, "type")?,
        bytes: cache_size(&field(index, "size")?)?,
        line_bytes: field(index, "coherency_line_size")?.parse().ok()?,
        instances: 1,
    };
    Some((entry, field(index, "shared_cpu_list")?))
}

fn directories(path: &Path) -> impl Iterator<Item = std::path::PathBuf> {
    fs::read_dir(path)
        .into_iter()
        .flatten()
        .flatten()
        .map(|f| f.path())
}

fn caches(root: &Path) -> Vec<Cache> {
    // Every sibling sees the same shared cache. Count its CPU list once.
    let mut groups = BTreeMap::new();
    for cpu in directories(root) {
        for index in directories(&cpu.join("cache")) {
            let Some((cache, cpus)) = cache(&index) else {
                continue;
            };
            let key = (cache.level, cache.kind, cache.bytes, cache.line_bytes);
            groups.entry(key).or_insert_with(BTreeSet::new).insert(cpus);
        }
    }
    groups
        .into_iter()
        .map(|((level, kind, bytes, line_bytes), lists)| Cache {
            level,
            kind,
            bytes,
            line_bytes,
            instances: lists.len(),
        })
        .collect()
}

fn pci_adapter(path: &Path) -> Option<Graphics> {
    if !field(path, "class")?.starts_with("0x03") {
        return None;
    }
    let id = |key| u32::from_str_radix(field(path, key)?.trim_start_matches("0x"), 16).ok();
    let vendor_id = id("vendor")?;
    let device_id = id("device")?;
    let driver = fs::read_link(path.join("driver"))
        .ok()
        .and_then(|p| p.file_name()?.to_str().map(String::from));
    let name = field(path, "product_name")
        .or_else(|| {
            let root = Path::new("/proc/driver/nvidia/gpus").join(path.file_name()?);
            let info = field(&root, "information")?;
            info.lines()
                .find_map(|l| l.strip_prefix("Model:"))
                .map(|s| s.trim().to_owned())
        })
        .unwrap_or_else(|| format!("PCI {vendor_id:04x}:{device_id:04x}"));
    Some(Graphics {
        name,
        vendor_id,
        device_id,
        driver,
        backend: None,
        device_type: None,
    })
}

fn adapters() -> Vec<Graphics> {
    #[cfg(feature = "gpu")]
    let mut adapters = native_adapters();
    #[cfg(not(feature = "gpu"))]
    let mut adapters = Vec::<Graphics>::new();
    let known: BTreeSet<_> = adapters
        .iter()
        .map(|a| (a.vendor_id, a.device_id))
        .collect();
    let devices = directories(Path::new("/sys/bus/pci/devices")).filter_map(|p| pci_adapter(&p));
    adapters.extend(devices.filter(|a| !known.contains(&(a.vendor_id, a.device_id))));
    adapters.sort_by(|a, b| (&a.name, &a.backend).cmp(&(&b.name, &b.backend)));
    adapters
}

#[cfg(feature = "gpu")]
fn native_adapters() -> Vec<Graphics> {
    use egui_wgpu::wgpu;
    let mut descriptor = wgpu::InstanceDescriptor::new_without_display_handle();
    descriptor.backends = wgpu::Backends::PRIMARY & wgpu::Instance::enabled_backend_features();
    if descriptor.backends.is_empty() {
        return Vec::new();
    }
    let instance = wgpu::Instance::new(descriptor);
    pollster::block_on(instance.enumerate_adapters(wgpu::Backends::PRIMARY))
        .into_iter()
        .map(|adapter| {
            let info = adapter.get_info();
            Graphics {
                name: info.name,
                vendor_id: info.vendor,
                device_id: info.device,
                driver: (!info.driver.is_empty()).then_some(info.driver),
                backend: Some(format!("{:?}", info.backend)),
                device_type: Some(format!("{:?}", info.device_type)),
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reports_only_known_cores_and_counts_threads() {
        let info = "processor: 0\nmodel name: CPU\ncore id: 0\n\nprocessor: 1\nmodel name: CPU\ncore id: 0";
        let packages = packages(info);
        assert_eq!(packages[0].cores, Some(1));
        assert_eq!(packages[0].threads, Some(2));
    }

    #[test]
    fn cache_sizes_are_binary_and_checked() {
        assert_eq!(cache_size("32K"), Some(32 * 1024));
        assert_eq!(cache_size("8M"), Some(8 * 1024 * 1024));
        assert_eq!(cache_size("unknown"), None);
        assert_eq!(cache_size(&format!("{}G", usize::MAX)), None);
    }
}
