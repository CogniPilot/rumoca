// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check both external arms before allowing a native replay on their inputs.
mod contacts;
pub(crate) mod samples;
pub(crate) mod walking;
pub(crate) mod window;

use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context, Result, ensure};
use sha2::{Digest, Sha256};
use std::process::Command;
use std::{collections::BTreeMap, fs, path::Path};

const CASES: [&str; 3] = ["free", "mf_s0", "mf_s1"];
const HELD_OUT: [&str; 3] = ["free", "mf_s2", "mf_s3"];

pub(super) fn corpora(held_out: bool) -> [&'static str; 3] {
    if held_out { HELD_OUT } else { CASES }
}

fn recorded_cases(meta: &Fields) -> Result<[&'static str; 3]> {
    let Some(value) = meta.get("cases") else {
        // The original capture protocol recorded only the two paper corpora.
        return Ok(CASES);
    };
    [CASES, HELD_OUT]
        .into_iter()
        .find(|cases| cases.join(",") == *value)
        .context("unknown G1 corpus selection")
}
const INPUTS: [(&str, u64); 6] = [
    ("q", 36),
    ("v", 35),
    ("w", 35),
    ("u", 29),
    ("friction", 1),
    ("com", 3),
];
const OUTPUTS: [(&str, u64); 4] = [("next_q", 36), ("next_v", 35), ("next_w", 35), ("info", 4)];
const NABLA_TAPE: &[(&str, u64)] = &[
    ("advanced", 4 * 35),
    ("flags", 4),
    ("pairs", 4 * 64 * 2),
    ("cot_q", 36),
    ("cot_v", 35),
    ("grad_q", 36),
    ("grad_v", 35),
    ("grad_u", 29),
    ("adjoint_flags", 1),
];
const WARP_REPLAY: &[(&str, u64)] = &[("smooth", 4 * 70), ("overflow", 1)];
const FIXTURE: &str = "757b0997d992073b645732a1daaeab92587f00e29691b93aa76094a3f02ef379";

type Fields = BTreeMap<String, String>;

/// The G1 experiment targets the same physical device across three processes.
/// Bind by UUID, since the CUDA and nvidia-smi ordinal orders can differ.
pub(in crate::benchmark_cmd) fn device_stamp(command: &mut Command) -> Result<String> {
    let selected = crate::benchmark_cmd::robot_study::machine::device_uuid()?;
    let device = Command::new("nvidia-smi")
        .arg("--id")
        .arg(&selected)
        .args([
            "--query-gpu=uuid,name,driver_version",
            "--format=csv,noheader",
        ])
        .output()?;
    ensure!(device.status.success(), "cannot identify selected GPU");
    let row = std::str::from_utf8(&device.stdout)?.trim();
    let mut columns = row.split(", ");
    let uuid = columns
        .next()
        .filter(|v| v.starts_with("GPU-"))
        .context("missing GPU UUID")?;
    ensure!(uuid == selected, "selected GPU changed");
    let name = columns.next().context("missing GPU name")?;
    let driver = columns.next().context("missing driver")?;
    let identity = format!("{:x}", Sha256::digest(uuid.as_bytes()));
    command.env("CUDA_VISIBLE_DEVICES", uuid);
    println!("G1 GPU 0: {name}, driver {driver}, device SHA-256 {identity}");
    Ok(format!(
        "key\tvalue\ngpu.name\t{name}\ngpu.driver\t{driver}\ndevice_sha256\t{identity}\n"
    ))
}

/// Bind the reference and replay to the same physical device and driver.
pub(crate) fn pin(command: &mut Command, reference: Option<&Path>) -> Result<()> {
    let stamp = device_stamp(command)?;
    if let Some(root) = reference {
        let data = fields(
            &fs::read_to_string(root.join("provenance.tsv"))?,
            "key\tvalue",
        )?;
        for (key, value) in fields(&stamp, "key\tvalue")? {
            ensure!(
                data.get(&key) == Some(&value),
                "G1 reference differs from local {key}"
            );
        }
    }
    Ok(())
}

pub(crate) struct Capture {
    meta: Fields,
    hashes: Fields,
    pub(crate) cases: [&'static str; 3],
}

impl Capture {
    pub(crate) fn check_exact_adjoint(&self) -> Result<()> {
        ensure!(
            self.meta.get("vjp.normal").map(String::as_str) == Some("0")
                && self.meta.get("vjp.clamp_kv").map(String::as_str) == Some("1"),
            "expected exact contact normals and clamped actuator gradients"
        );
        Ok(())
    }

    pub(crate) fn check_split_replay(&self, dir: &Path, library: &Path) -> Result<()> {
        let matches = |key: &str, value: &str| self.meta.get(key).is_some_and(|v| v == value);
        ensure!(
            matches("nabla.engine", "g1")
                && matches("nabla.forward", "split")
                && matches("nabla.forward_defines", "[]")
                && matches("nabla.maxcon", "64")
                && matches("nabla.nefc", "192")
                && matches("library_sha256", &hash(library)?),
            "expected the captured G1 split library"
        );
        let packed = "model/constants.bin";
        let bytes = checked_file(dir, &self.hashes, packed)?;
        ensure!(
            bytes == 12920 && matches("nabla.consts_sha256", &hash(&dir.join(packed))?),
            "constants differ from the captured G1 library"
        );
        Ok(())
    }
}

fn fields(text: &str, header: &str) -> Result<Fields> {
    let mut lines = text.lines();
    ensure!(lines.next() == Some(header), "invalid G1 metadata header");
    let mut values = Fields::new();
    for line in lines {
        let (name, value) = line.split_once('\t').context("incomplete G1 metadata")?;
        ensure!(
            !value.is_empty() && values.insert(name.into(), value.into()).is_none(),
            "empty or duplicate G1 field {name}"
        );
    }
    Ok(values)
}

fn checked_file(dir: &Path, hashes: &Fields, name: &str) -> Result<u64> {
    let path = dir.join(name);
    ensure!(
        hashes.get(name) == Some(&hash(&path)?),
        "G1 checksum mismatch for {}",
        path.display()
    );
    Ok(fs::metadata(path)?.len())
}

fn median(bytes: &[u8]) -> Result<f64> {
    ensure!(bytes.len() == 40, "expected five retained G1 rounds");
    let mut rounds: Vec<_> = bytes
        .as_chunks::<8>()
        .0
        .iter()
        .copied()
        .map(f64::from_le_bytes)
        .collect();
    ensure!(
        rounds.iter().all(|s| s.is_finite() && *s > 0.),
        "invalid G1 sample"
    );
    rounds.sort_by(f64::total_cmp);
    Ok(rounds[2])
}

fn replay_fields(meta: &Fields, warp: bool) -> Result<Vec<(&'static str, u64)>> {
    let mut fields = if warp { WARP_REPLAY } else { NABLA_TAPE }.to_vec();
    if let Some(schema) = meta.get("tape.implicit") {
        ensure!(
            !warp && schema == "lower-packed-f32-v1",
            "unknown G1 implicit factor"
        );
        fields.push(("implicit", 4 * 630));
    }
    if let Some(schema) = meta.get("split.stages") {
        ensure!(
            !warp && schema == "qsm-qacc0-D-aref-v1",
            "unknown G1 split stages"
        );
        fields.extend([("smooth", 4 * 70), ("rows", 4 * 2 * 192)]);
    }
    if let Some(schema) = meta.get("split.newton") {
        let budgets = match (warp, schema.as_str()) {
            (false, "first-H-qa-qadv-v1") => 1,
            (false, "two-H-qa-qadv-v2") => 2,
            _ => anyhow::bail!("unknown Newton prefix"),
        };
        fields.push(("newton", 4 * 700 * budgets));
    }
    Ok(fields)
}

pub(crate) fn inspect(dir: &Path, worlds: u32, warp: bool) -> Result<Capture> {
    let hashes = fields(&fs::read_to_string(dir.join("sha256.tsv"))?, "path\tsha256")?;
    checked_file(dir, &hashes, "provenance.tsv")?;
    let meta = fields(
        &fs::read_to_string(dir.join("provenance.tsv"))?,
        "key\tvalue",
    )?;
    let (engine, pin) = if warp {
        ("MuJoCo Warp", ("packages.mujoco-warp", "3.17.0"))
    } else {
        ("NablaEngine", ("nabla.commit", &super::ENGINE[..7]))
    };
    for (field, value) in [
        ("model_sha256", FIXTURE),
        ("worlds", &worlds.to_string()),
        ("iterations", "10"),
        ("substeps", "4"),
        ("packages.mujoco", "3.17.0"),
        pin,
    ] {
        ensure!(
            meta.get(field).map(String::as_str) == Some(value),
            "{engine} G1 {field} must equal {value}"
        );
    }
    let evidence = replay_fields(&meta, warp)?;
    let cases = recorded_cases(&meta)?;
    for case in cases {
        if let Some(schema) = meta.get("split.geometry") {
            ensure!(
                !warp && schema == "active-J16-v1",
                "unknown G1 geometry schema"
            );
            let bytes = checked_file(dir, &hashes, &format!("{case}/contacts.bin"))?;
            ensure!(bytes % (80 * 4) == 0, "invalid contact record");
        }
        for (name, width) in INPUTS
            .into_iter()
            .chain(OUTPUTS)
            .chain([("ticks", 4 * 110)])
            .chain(evidence.iter().copied())
        {
            let bytes = checked_file(dir, &hashes, &format!("{case}/{name}.bin"))?;
            ensure!(
                bytes == u64::from(worlds) * 4 * width,
                "{engine} G1 {case}/{name} size mismatch"
            );
        }
        for name in ["rounds.bin", "seconds.bin", "timing.tsv"] {
            checked_file(dir, &hashes, &format!("{case}/{name}"))?;
        }
        let batch = dir.join(case);
        let seconds = median(&fs::read(batch.join("rounds.bin"))?)?;
        ensure!(
            fs::read(batch.join("seconds.bin"))? == seconds.to_le_bytes(),
            "G1 median mismatch"
        );
        println!("{engine} G1 {case} {worlds} worlds {:.6} ms", seconds * 1e3);
    }
    Ok(Capture {
        meta,
        hashes,
        cases,
    })
}

fn matched(nabla: &Capture, warp: &Capture) -> Result<()> {
    ensure!(nabla.cases == warp.cases, "different G1 corpus selections");
    for key in [
        "gpu.name",
        "gpu.driver",
        "device_sha256",
        "metadata_sha256",
        "protocol_sha256",
    ] {
        ensure!(
            nabla.meta.contains_key(key) && nabla.meta.get(key) == warp.meta.get(key),
            "G1 hardware or protocol mismatch at {key}"
        );
    }
    for case in nabla.cases {
        for (name, _) in INPUTS {
            let path = format!("{case}/{name}.bin");
            ensure!(
                nabla.hashes.contains_key(&path)
                    && nabla.hashes.get(&path) == warp.hashes.get(&path),
                "different G1 inputs for {path}"
            );
        }
    }
    Ok(())
}

fn aligned_solver(meta: &Fields) -> Result<bool> {
    // The first procedure captures predate the label. Always verify the
    // values read back from the device, even for an unlabelled capture.
    let aligned = match meta.get("warp.solver_budget").map(String::as_str) {
        None | Some("procedure") => false,
        Some("aligned") => true,
        _ => anyhow::bail!("unknown G1 solver budget"),
    };
    let tolerance = meta
        .get("warp.tolerance")
        .context("missing G1 Newton tolerance")?
        .parse::<f32>()?;
    let cap = if aligned { "40" } else { "8" };
    ensure!(
        tolerance == if aligned { 1e-8 } else { 1e-6 }
            && meta.get("warp.ls_iterations").map(String::as_str) == Some(cap),
        "G1 device settings differ from the stated solver budget"
    );
    Ok(aligned)
}

pub(crate) struct Comparison {
    pub(crate) aligned_budget: bool,
    pub(crate) same_contacts: bool,
    pub(crate) cases: [&'static str; 3],
}

pub(crate) fn compare(left: &Path, right: &Path, worlds: u32) -> Result<Comparison> {
    let nabla = inspect(left, worlds, false)?;
    let warp = inspect(right, worlds, true)?;
    matched(&nabla, &warp)?;
    for (key, expected) in [
        ("packages.warp-lang", "1.18.0"),
        ("warp.timestep", "0.005"),
        ("warp.integrator", "3"),
        ("warp.solver", "2"),
        ("warp.cone", "0"),
        ("warp.is_sparse", "True"),
        ("warp.graph_conditional", "True"),
        ("warp.capacity", "procedure"),
        ("naconmax", if worlds == 1 { "54" } else { "94687" }),
        ("nconmax", "24"),
        ("njmax", "128"),
    ] {
        ensure!(
            warp.meta.get(key).map(String::as_str) == Some(expected),
            "unexpected G1 {key}"
        );
    }
    let aligned = aligned_solver(&warp.meta)?;
    if aligned {
        println!("G1 Warp sensitivity run with 1e-8 tolerance and 40 line-search iterations");
    } else {
        println!("G1 Warp procedure with 1e-6 tolerance and 8 line-search iterations");
    }
    Ok(Comparison {
        cases: nabla.cases,
        aligned_budget: aligned,
        same_contacts: contacts::compare((left, &nabla), (right, &warp))?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn refuse_mixed_or_mislabeled_budgets() {
        let mut meta = Fields::from([
            ("warp.tolerance".into(), "9.999999974752427e-07".into()),
            ("warp.ls_iterations".into(), "8".into()),
        ]);
        assert!(!aligned_solver(&meta).unwrap());
        meta.insert("warp.tolerance".into(), "1e-8".into());
        assert!(aligned_solver(&meta).is_err());
        meta.insert("warp.ls_iterations".into(), "40".into());
        assert!(aligned_solver(&meta).is_err());
        meta.insert("warp.solver_budget".into(), "aligned".into());
        assert!(aligned_solver(&meta).unwrap());
        meta.insert("warp.ls_iterations".into(), "8".into());
        assert!(aligned_solver(&meta).is_err());
    }

    #[test]
    fn retained_time_requires_five_positive_samples() {
        let mut raw = [4., 2., 5., 1., 3.].map(f64::to_le_bytes).concat();
        assert_eq!(median(&raw).unwrap(), 3.);
        assert!(median(&raw[..32]).is_err());
        raw[..8].copy_from_slice(&f64::NAN.to_le_bytes());
        assert!(median(&raw).is_err());
    }

    #[test]
    fn held_out_corpora_cannot_mix_with_development_inputs() {
        let mut meta = Fields::new();
        assert_eq!(recorded_cases(&meta).unwrap(), CASES);
        for cases in [CASES, HELD_OUT] {
            meta.insert("cases".into(), cases.join(","));
            assert_eq!(recorded_cases(&meta).unwrap(), cases);
        }
        for invalid in ["free,mf_s1,mf_s3", "mf_s1", "free,mf_s0,mf_s0", "../"] {
            meta.insert("cases".into(), invalid.into());
            assert!(recorded_cases(&meta).is_err());
        }
    }

    #[test]
    fn captures_must_share_the_device_and_all_six_inputs_per_corpus() {
        let capture = || Capture {
            cases: CASES,
            meta: [
                "gpu.name",
                "gpu.driver",
                "device_sha256",
                "metadata_sha256",
                "protocol_sha256",
            ]
            .map(|k| (k.into(), "pinned".into()))
            .into(),
            hashes: CASES
                .into_iter()
                .flat_map(|case| INPUTS.map(|(k, _)| (format!("{case}/{k}.bin"), "same".into())))
                .collect(),
        };
        let mut other = capture();
        assert!(matched(&capture(), &other).is_ok());
        other.cases = HELD_OUT;
        assert!(matched(&capture(), &other).is_err());
        other.cases = CASES;
        other
            .hashes
            .insert("mf_s1/com.bin".into(), "different".into());
        assert!(matched(&capture(), &other).is_err());
        let mut changed = capture();
        changed.meta.remove("gpu.driver");
        assert!(matched(&capture(), &changed).is_err());
        assert!(fields("a\nk\t1\nk\t2", "a").is_err());
    }
}
