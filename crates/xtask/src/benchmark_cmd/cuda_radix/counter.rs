//! Build the pinned CUDA counter deployment from the Modelica arithmetic.

use super::{
    Args, build_library, checked, compile_model, create_build, nvcc, prepare_target, run_probe,
};
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct CounterArgs {
    #[command(flatten)]
    device: Args,
    /// Directory containing the independent radix build for the replay.
    #[arg(long, required_if_eq("check", "true"), requires = "check")]
    radix: Option<PathBuf>,
}

fn integer_sum_overlay(cccl: &Path, overlay: &Path) -> Result<()> {
    let relative = Path::new("cuda/std/__functional/operations.h");
    let source = fs::read_to_string(cccl.join(relative))?;
    let addition = "    return ::cuda::std::forward<_T1>(__t) + ::cuda::std::forward<_T2>(__u);";
    ensure!(
        source.contains("struct _CCCL_TYPE_VISIBILITY_DEFAULT plus<void>")
            && source.matches(addition).count() == 1,
        "Expected the CCCL 3.4.3 transparent addition functor"
    );
    // CUB's tuning and warp-scan code recognize the transparent addition
    // type. Retain it and bind the checked addition for signed 32-bit words.
    let word_add = r#"#ifdef RMC_COUNTER_ADD
#define RMC_SCAN_WORD_ADDITION 1
    if constexpr (::std::is_same_v<::std::remove_cv_t<::std::remove_reference_t<_T1>>, int> &&
                  ::std::is_same_v<::std::remove_cv_t<::std::remove_reference_t<_T2>>, int>) {
      return RMC_COUNTER_ADD(::cuda::std::forward<_T1>(__t), ::cuda::std::forward<_T2>(__u));
    }
#endif"#;
    let header = overlay.join(relative);
    fs::create_dir_all(header.parent().context("CCCL Integer scan overlay path")?)?;
    fs::write(
        header,
        source.replace(addition, &format!("{word_add}\n{addition}")),
    )?;
    Ok(())
}

pub(crate) fn run(root: &Path, args: &CounterArgs) -> Result<()> {
    let device = &args.device;
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let output = create_build(device)?;
    let target = output.join("target");
    let generated = output.join("generated");
    let mut output_files = vec![
        "standalone_counter.cu",
        "standalone_counter.h",
        "standalone_integer_buffers.cuh",
        "warp_scatter_integers.cuh",
    ];
    if device.check {
        output_files.push("counter_reference.cu");
    }
    prepare_target(
        root,
        &fixture,
        &target,
        &output_files,
        super::CallPrecision::Binary32,
    )?;
    let expressions = fs::read_to_string(fixture.join("warp_value_expressions.jinja"))?;
    let integers = target.join("warp_scatter_integers.cuh.jinja");
    let template = fs::read_to_string(&integers)?;
    fs::write(integers, format!("{expressions}\n{template}"))?;
    compile_model(root, device, &output, &fixture, "WarpScatterIntegers")?;
    let overlay = output.join("cccl-overlay");
    integer_sum_overlay(&device.cccl_include, &overlay)?;
    checked(
        nvcc(device, &generated, Some(&overlay))
            .arg("--cubin")
            .arg(generated.join("standalone_counter.cu"))
            .arg("-o")
            .arg(output.join("counter.cubin")),
    )?;
    build_library(
        device,
        &generated,
        Some(&overlay),
        &output,
        "standalone_counter",
        "rumoca_counter",
    )?;
    if device.check {
        let radix = args
            .radix
            .as_deref()
            .context("Counter replay needs --radix")?
            .canonicalize()?;
        build_library(
            device,
            &generated,
            None,
            &output,
            "counter_reference",
            "rumoca_counter_reference",
        )?;
        run_probe(
            device,
            &super::scatter_fixtures(root).join("standalone_counter_check.rs"),
            &output.join("check_counter"),
            &[&output, &radix],
            &["rumoca_counter", "rumoca_counter_reference", "rumoca_radix"],
            &[&output.join("counter_graph.dot")],
        )?;
    }
    println!("{}", output.display());
    Ok(())
}
