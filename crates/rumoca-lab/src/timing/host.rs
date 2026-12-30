//! Native CPU inventory shared by the hardware report and desktop launcher.
use std::{
    collections::{BTreeMap, BTreeSet},
    env, fs,
};

#[derive(Default)]
pub struct Package {
    pub name: String,
    pub ids: BTreeSet<String>,
    pub flags: BTreeSet<String>,
    pub threads: usize,
}

pub fn processors(info: &str) -> BTreeMap<String, Package> {
    let mut packages = BTreeMap::new();
    for cpu in info.split("\n\n") {
        let fields: BTreeMap<_, _> = cpu
            .lines()
            .filter_map(|l| l.split_once(':'))
            .map(|(k, v)| (k.trim(), v.trim()))
            .collect();
        if !fields.contains_key("processor") {
            continue;
        }
        let value = |k| fields.get(k).copied().unwrap_or_default();
        let id = value("physical id");
        let name = ["model name", "Hardware", "Processor", "cpu"]
            .iter()
            .map(|k| value(k))
            .find(|s| !s.is_empty())
            .unwrap_or(env::consts::ARCH);
        let key = if id.is_empty() { name } else { id };
        let package: &mut Package = packages.entry(key.to_owned()).or_default();
        package.name = name.to_owned();
        package.threads += 1;
        let core = value("core id");
        if !core.is_empty() {
            package.ids.insert(core.to_owned());
        }
        for set in ["flags", "Features"] {
            package
                .flags
                .extend(value(set).split_whitespace().map(ToOwned::to_owned));
        }
    }
    packages
}

pub fn machine_features() -> Vec<&'static str> {
    #[cfg(any(target_arch = "x86", target_arch = "x86_64"))]
    let flags = [
        ("SSE2", is_x86_feature_detected!("sse2")),
        ("SSE4.2", is_x86_feature_detected!("sse4.2")),
        ("AVX", is_x86_feature_detected!("avx")),
        ("AVX2", is_x86_feature_detected!("avx2")),
        ("AVX512F", is_x86_feature_detected!("avx512f")),
        ("FMA", is_x86_feature_detected!("fma")),
        ("FP16", is_x86_feature_detected!("f16c")),
        ("BMI2", is_x86_feature_detected!("bmi2")),
    ];
    #[cfg(target_arch = "aarch64")]
    let flags = [
        ("NEON", std::arch::is_aarch64_feature_detected!("neon")),
        ("FP16", std::arch::is_aarch64_feature_detected!("fp16")),
        (
            "DotProd",
            std::arch::is_aarch64_feature_detected!("dotprod"),
        ),
        ("SVE", std::arch::is_aarch64_feature_detected!("sve")),
        ("SVE2", std::arch::is_aarch64_feature_detected!("sve2")),
    ];
    #[cfg(not(any(target_arch = "x86", target_arch = "x86_64", target_arch = "aarch64")))]
    let flags: [(&str, bool); 0] = [];
    flags
        .into_iter()
        .filter_map(|(name, enabled)| enabled.then_some(name))
        .collect()
}

pub fn platform() -> String {
    let os = fs::read_to_string("/etc/os-release")
        .ok()
        .and_then(|s| {
            s.lines()
                .find_map(|l| l.strip_prefix("PRETTY_NAME="))
                .map(|s| s.trim_matches('"').to_owned())
        })
        .unwrap_or_else(|| env::consts::OS.into());
    format!("{os} · {}", env::consts::ARCH)
}
