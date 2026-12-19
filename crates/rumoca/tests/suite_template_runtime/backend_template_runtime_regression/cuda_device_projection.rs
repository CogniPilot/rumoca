//! NVCC compiles the ME projection kernel built for a device: each test
//! model's device unit, from the model its FMI component retains and from the
//! simulation lowering a device target passes, with a kernel that runs one
//! lane per point, so every kernel entry a lane reaches is compiled to device
//! code.

use super::*;
use crate::me_projection_device::{
    device_unit, lane_harness, models, solve_device_unit, state_count,
};

#[test]
fn cuda_ode_shared_projection_kernel_compiles_with_required_nvcc() {
    let available = Command::new("nvcc").arg("--version").output().is_ok();
    if !crate::template_runtime_policy::prerequisites_are_available(
        "NVCC device projection build",
        &[("NVCC", available)],
    ) {
        return;
    }
    let work = tempfile::tempdir().expect("device projection work directory");
    for (compiled, model) in models() {
        let units = [
            ("fmi", device_unit(&compiled)),
            ("solve", solve_device_unit(&compiled)),
        ];
        for (lowering, unit) in units {
            let source = work.path().join(format!("{model}_{lowering}.cu"));
            let unit = lane_harness(&unit, "Y 0\nP 0\n", state_count(&compiled));
            fs::write(&source, unit).expect("write the device unit");
            run_checked(
                Command::new("nvcc")
                    .args([
                        "-std=c++17",
                        "--fmad=false",
                        "-Werror",
                        "all-warnings",
                        "-c",
                    ])
                    .arg(&source)
                    .arg("-o")
                    .arg(work.path().join(format!("{model}_{lowering}.o"))),
                &format!("compile the device projection kernel of {model} ({lowering}) with NVCC"),
            );
        }
    }
}

/// What NVCC refuses in a device unit is printed only into host units: the
/// GCC optimize pragma and the host vector tile of the matrix product. This
/// holds where NVCC is absent too.
#[test]
fn cuda_ode_device_unit_prints_no_host_only_kernel_code() {
    let mut products = 0;
    for (compiled, model) in models() {
        let units = [
            ("fmi", device_unit(&compiled)),
            ("solve", solve_device_unit(&compiled)),
        ];
        for (lowering, unit) in units {
            products += usize::from(unit.contains("rmc_matmul_f64"));
            for host_only in [
                "#pragma GCC push_options",
                "#pragma GCC optimize",
                "vector_size",
            ] {
                assert!(
                    !unit.contains(host_only),
                    "{model} ({lowering}) prints `{host_only}` into its device unit"
                );
            }
        }
    }
    assert!(products > 0, "a device unit prints the matrix product");
}
