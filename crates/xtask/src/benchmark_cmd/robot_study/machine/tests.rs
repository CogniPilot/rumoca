// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Host, Machine, describe, select_uuid, toolkit};
use anyhow::Result;

const GPUS: &str = concat!(
    "GPU-aaaa, 00000000:0A:00.0\n",
    "GPU-aaab, 00000000:FC:00.0\n"
);
const AMPERE: &str =
    "NVIDIA GeForce RTX 3090, 8.6, 24576, 595.71.05, 350.00, 44.9, 45, 1800, 9751, 23710";
const BLACKWELL: &str =
    "NVIDIA GeForce RTX 5090, 12.0, 32607, 615.42, 575.0, N/A, 50, 2407, 14001, 32000";
const NVCC: &str = "nvcc: NVIDIA (R) Cuda compiler driver\nCuda compilation tools, release 13.4, V13.4.92\nBuild cuda_13.4.r13.4/compiler.38855100_0";
const TARGETS: &str = "sm_86\nsm_90\nsm_120\nsm_121";

fn fixture(row: &str) -> Result<Machine> {
    let host = Host {
        platform: "linux-x86_64".into(),
        cpu: None,
        cpu_affinity: Some("12-17".into()),
        memory: None,
        rustc: "rustc 1.95.0".into(),
        gcc: Some("15.2.0".into()),
    };
    describe("GPU-aaaa".into(), row, NVCC, TARGETS, host)
}

#[test]
fn visibility_uses_first_selector_and_cuda_logical_order() -> Result<()> {
    let pci = || Ok("00000000:fc:00.0".into());
    assert_eq!(select_uuid(GPUS, None, pci)?, "GPU-aaab");
    assert_eq!(select_uuid(GPUS, Some("0,1"), pci)?, "GPU-aaab");
    assert_eq!(
        select_uuid(GPUS, Some("GPU-aaaa,GPU-aaab"), pci)?,
        "GPU-aaaa"
    );
    assert_eq!(select_uuid("GPU-abba, x", Some("GPU-ab"), pci)?, "GPU-abba");
    for bad in ["-1", "", "GPU-aaa", "GPU-bbbb", "GPU-", "MIG-123"] {
        assert!(select_uuid(GPUS, Some(bad), pci).is_err(), "{bad}");
    }
    assert!(select_uuid("GPU-aaaa, x", Some("1"), pci).is_err());
    assert!(select_uuid(GPUS, Some("0"), || Ok("FFFF".into())).is_err());
    Ok(())
}

#[test]
fn provenance_reports_measured_limits_without_raw_uuid() -> Result<()> {
    let card = fixture(AMPERE)?;
    assert_eq!(card.arch, "sm_86");
    assert_eq!(card.power_limit_w, Some(350.0));
    assert_eq!(card.memory_mib, 24576);
    let card = fixture(BLACKWELL)?;
    assert_eq!(card.arch, "sm_120");
    assert_eq!(card.nvcc, "13.4.92");
    assert_eq!(card.initial_power_w, None);
    assert_eq!(card.memory_mib, 32607);
    let json = serde_json::to_string(&card)?;
    assert!(!json.contains(&card.uuid));
    assert!(json.contains("device_sha256"));
    assert!(fixture(&format!("{AMPERE}\n{BLACKWELL}")).is_err());
    assert!(fixture(&AMPERE.replace("24576", "N/A")).is_err());
    assert!(fixture(&BLACKWELL.replace("12.0", "10.0")).is_err());
    Ok(())
}

#[test]
fn requires_compatible_driver_and_native_code_target() -> Result<()> {
    let mut card = fixture(AMPERE)?;
    card.check_driver_for_cuda13()?;
    card.driver = "575.57.08".into();
    assert!(card.check_driver_for_cuda13().is_err());
    let nvcc12 = "Cuda compilation tools, release 12.9, V12.9.86";
    assert_eq!(toolkit(nvcc12, TARGETS, "sm_120", "575.57.08")?, "12.9.86");
    assert!(toolkit(nvcc12, TARGETS, "sm_120", "535.0").is_err());
    assert!(toolkit(NVCC, "sm_120a\nsm_86", "sm_120", "615.99").is_err());
    assert!(toolkit(NVCC, TARGETS, "sm_86", "575.57").is_err());
    assert!(toolkit("garbage", TARGETS, "sm_86", "600.0").is_err());
    Ok(())
}

#[test]
fn compiler_discovery_respects_explicit_path_and_search_order() -> Result<()> {
    let dir = tempfile::tempdir()?;
    let root = dir.path().canonicalize()?;
    let cuda = root.join("bin/nvcc");
    let on_path = root.join("nvcc");
    std::fs::create_dir(root.join("bin"))?;
    std::fs::write(&cuda, b"toolkit")?;
    let resolve = |explicit| {
        super::resolve_nvcc(
            explicit,
            [root.clone()].into_iter(),
            [root.clone()].into_iter(),
        )
    };
    assert_eq!(resolve(None)?, cuda);
    std::fs::write(&on_path, b"path")?;
    assert_eq!(resolve(None)?, on_path);
    assert_eq!(resolve(Some(&cuda))?, cuda);
    assert!(resolve(Some(std::path::Path::new("missing"))).is_err());
    assert!(resolve(Some(&root)).is_err());
    Ok(())
}

#[test]
fn alternate_compiler_must_match_gpu_and_exact_patch_release() -> Result<()> {
    let card = fixture(BLACKWELL)?;
    card.check_toolkit(NVCC, TARGETS, "13.4.92")?;
    assert!(
        card.check_toolkit(NVCC, "sm_86 sm_120a", "13.4.92")
            .is_err()
    );
    assert!(card.check_toolkit(NVCC, TARGETS, "12.9.86").is_err());
    let release = "Cuda compilation tools, release 12.9, V12.9.86";
    card.check_toolkit(release, TARGETS, "12.9.86")?;
    assert!(
        card.check_toolkit(&format!("{release}0"), TARGETS, "12.9.86")
            .is_err()
    );
    Ok(())
}
