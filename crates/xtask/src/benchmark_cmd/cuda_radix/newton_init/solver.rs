// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Deploy the same generated kernels for both standalone and audited rollouts.
//! The audit supplies a matching reference for each generated entry point.

use super::super::binned::stage_gradient_headers;
use super::{
    Builds, NewtonInitArgs, PRECISE_CUDA, build_resident, build_scatter_producer, compile_kernel,
    generate_resident, machine_code,
};
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

struct Program {
    stage: &'static str,
    model: &'static str,
    source: &'static str,
    artifact: &'static str,
    flags: &'static [&'static str],
    entries: &'static [(&'static str, &'static str)],
}

struct Deployment<'a> {
    program: Program,
    cubin: Option<PathBuf>,
    references: &'a [PathBuf],
}

impl<'a> Deployment<'a> {
    // This entry uses a different launch contract. Keep the ordinary scatter
    // artifact intact and never take this one from --replay-stages.
    fn warp_gradient(root: &Path, args: &NewtonInitArgs, output: &Path) -> Result<Self> {
        let binned = args
            .binned
            .as_deref()
            .context("--warp-gradient requires --binned")?;
        let mut device = args.device.clone();
        device.output = output.join("warp-gradient");
        let program = GRADIENT_SCATTER;
        let source = format!("{}_resident.cu", program.source);
        let directory = generate_resident(
            root,
            &device,
            program.model,
            &format!("{}_owners.cuh", program.source),
            &[
                &source,
                "warp_launch_abi.cuh",
                "newton_binned_warp.cuh",
                "newton_scatter_index.cuh",
            ],
            None,
        )?;
        stage_gradient_headers(root, binned, &directory.join("generated"))?;
        let mut flags = program.flags.to_vec();
        flags.push("-DRMC_WARP_GRADIENT=1");
        if args.direct_scatter {
            flags.push("-DRMC_DIRECT_SCATTER=1");
        }
        if args.fused_scatter {
            flags.push("-DRMC_FUSED_SCATTER=1");
        }
        let cubin = compile_kernel(&device, &directory, &source, program.artifact, &flags)?;
        Ok(Self {
            program,
            cubin: Some(cubin),
            references: &[],
        })
    }

    fn build(
        root: &Path,
        args: &NewtonInitArgs,
        output: &Path,
        program: Program,
        references: &'a [PathBuf],
    ) -> Result<Self> {
        let mut deployment = Self {
            program,
            cubin: None,
            references,
        };
        let standalone = args.standalone_rollout
            || (deployment.program.stage == SETUP.stage
                && args.native_rollout
                && references.is_empty());
        if !standalone && references.is_empty() {
            return Ok(deployment);
        }
        let program = &deployment.program;
        let expected = if standalone { 0 } else { program.entries.len() };
        ensure!(
            references.len() == expected,
            "expected {expected} reference cubins for {}",
            program.stage
        );
        let mut device = args.device.clone();
        device.output = output.join(program.stage);
        if program.stage == FORCE_TRANSPOSE.stage && args.fused_scatter {
            deployment.cubin = Some(build_scatter_producer(
                root,
                args,
                &device,
                program.model,
                program.source,
            )?);
            return Ok(deployment);
        }
        let mut flags = program.flags.to_vec();
        let mut replay = args.replay_stages.as_deref();
        if [SETUP.stage, RAY.stage, ROW_UPDATE.stage].contains(&program.stage) {
            // Earlier stage archives lack the sparse initialization entries.
            replay = None;
        }
        if program.stage == COOPERATIVE_SEARCH.stage && args.cache_search_panels {
            flags.push("-DRMC_CACHE_SEARCH_PANELS=1");
            replay = None;
        }
        if program.stage == LINE_SEARCH.stage && !args.mjlab.mjlab_update.is_empty() {
            ensure!(standalone, "MJLab needs the standalone Newton line search");
            // The pinned Warp 4.1 reference and existing replay cubins use 50 trials.
            device.output = output.join("line-search-mjlab");
            flags.push("-DRMC_NEWTON_MJLAB_LINE=1");
            replay = None;
        }
        if program.stage == RAY.stage && args.packed_mass_gather {
            flags.push("-DRMC_PACKED_MASS_GATHER=1");
            replay = None;
        }
        if program.stage == ROW_UPDATE.stage && args.row_counter.is_some() {
            // Both Warp variants share the symbol, but the counter ABI adds nine arguments.
            flags.push("-DRMC_NEWTON_ORDERED_ROWS=1");
            replay = None;
        }
        let cubin = build_resident(
            root,
            (&device, replay),
            program.model,
            &format!("{}_owners.cuh", program.source),
            &[
                &format!("{}_resident.cu", program.source),
                "warp_launch_abi.cuh",
            ],
            program.artifact,
            &flags,
        )?;
        for (reference, &(entry, candidate)) in references.iter().zip(program.entries) {
            machine_code::compare_entry_layout(reference, entry, &cubin, candidate)?;
        }
        deployment.cubin = Some(cubin);
        Ok(deployment)
    }

    fn append(&self, run: &mut Command) {
        if let Some(cubin) = &self.cubin {
            run.arg(cubin);
            for (reference, &(entry, _)) in self.references.iter().zip(self.program.entries) {
                run.arg(reference).arg(entry);
            }
        }
    }

    fn stage<const N: usize>(&self, trace: &Path, names: [&str; N]) -> Result<()> {
        if let Some(generated) = &self.cubin {
            ensure!(
                self.references.is_empty() || N == self.references.len() + 1,
                "missing reference filename for {}",
                self.program.stage
            );
            fs::copy(generated, trace.join(names[0]))?;
            for (path, name) in self.references.iter().zip(&names[1..]) {
                fs::copy(path, trace.join(name))?;
            }
        }
        Ok(())
    }
}

const SETUP: Program = Program {
    stage: "setup",
    model: "Agibot089NewtonSetup",
    source: "newton_setup",
    artifact: "newton_setup.cubin",
    flags: PRECISE_CUDA,
    entries: &[
        (
            "_solve_init_dof__locals__kernel_dc58a153_cuda_kernel_forward",
            "sonic_newton_warm_start",
        ),
        (
            "_solve_init_efc_332d2fcc_cuda_kernel_forward",
            "sonic_newton_initialize_solver",
        ),
        (
            "_update_gradient_zero_grad_dot__locals__kernel_339ded4a_cuda_kernel_forward",
            "sonic_newton_initialize_gradient",
        ),
    ],
};

const CONVERGENCE: Program = Program {
    stage: "convergence",
    model: "Agibot089NewtonConvergence",
    source: "newton_convergence",
    artifact: "newton_convergence.cubin",
    flags: PRECISE_CUDA,
    entries: &[
        (
            "_solve_done__locals__kernel_e63b060a_cuda_kernel_forward",
            "sonic_newton_check_convergence",
        ),
        (
            "_qfrc_constraint_from_grad_8977c8e1_cuda_kernel_forward",
            "sonic_newton_recover_force",
        ),
    ],
};

const GRADIENT_SCATTER: Program = Program {
    stage: "gradient-scatter",
    model: "Agibot089NewtonGradientScatter",
    source: "newton_gradient_scatter",
    artifact: "newton_gradient_scatter.cubin",
    flags: PRECISE_CUDA,
    entries: &[
        (
            "_update_gradient_grad__locals__kernel_1d29a261_cuda_kernel_forward",
            "sonic_newton_initial_gradient_scatter",
        ),
        (
            "_update_gradient_grad__locals__kernel_214c673c_cuda_kernel_forward",
            "sonic_newton_stable_gradient_scatter",
        ),
    ],
};

const FORCE_TRANSPOSE: Program = Program {
    stage: "force-transpose",
    model: "Agibot089NewtonForceTranspose",
    source: "newton_force_transpose",
    artifact: "newton_force_transpose.cubin",
    flags: PRECISE_CUDA,
    entries: &[
        (
            "_init_qfrc_constraint_sparse__locals__kernel_67bcef72_cuda_kernel_forward",
            "sonic_newton_force_seed",
        ),
        (
            "_update_constraint_init_qfrc_constraint_blocks__locals__kernel_fbd83333_cuda_kernel_forward",
            "sonic_newton_force_transpose",
        ),
    ],
};

const COOPERATIVE_SEARCH: Program = Program {
    stage: "cooperative-search",
    model: "Agibot089NewtonCooperativeSearch",
    source: "newton_cooperative_search",
    artifact: "newton_cooperative_search.cubin",
    flags: PRECISE_CUDA,
    entries: &[
        (
            "_update_gradient_cholesky_blocked__locals__kernel_ac57c818_cuda_kernel_forward",
            "sonic_newton_cooperative_initial",
        ),
        (
            "_update_gradient_cholesky_blocked_skip_unchanged__locals__kernel_0e742023_cuda_kernel_forward",
            "sonic_newton_cooperative_stable",
        ),
    ],
};

const GRADIENT_UPDATE: Program = Program {
    stage: "gradient-update",
    model: "Agibot089NewtonGradientUpdate",
    source: "newton_gradient_update",
    artifact: "newton_gradient.cubin",
    flags: PRECISE_CUDA,
    entries: &[(
        "_update_gradient_zero_grad_dot__locals__kernel_b43c7597_cuda_kernel_forward",
        "sonic_newton_gradient_update",
    )],
};

const ROW_UPDATE: Program = Program {
    stage: "row-update",
    model: "Agibot089NewtonRowUpdate",
    source: "newton_row_update",
    artifact: "newton_rows.cubin",
    flags: PRECISE_CUDA,
    entries: &[(
        "_update_constraint_efc__locals__kernel_a9fb3715_cuda_kernel_forward",
        "sonic_newton_update_rows",
    )],
};

const LINE_SEARCH: Program = Program {
    stage: "line-search",
    model: "Agibot089LineSearch",
    source: "newton_line",
    artifact: "newton_line.cubin",
    flags: &["--use_fast_math"],
    entries: &[(
        "_linesearch_iterative_kernel__locals__kernel_c38cfdd5_cuda_kernel_forward",
        "sonic_newton_line_search",
    )],
};

const RAY: Program = Program {
    stage: "ray",
    model: "Agibot089NewtonRay",
    source: "newton_ray",
    artifact: "newton_ray.cubin",
    flags: PRECISE_CUDA,
    entries: &[
        (
            "mul_m_kernel__locals___mul_m_c662d07d_cuda_kernel_forward",
            "sonic_newton_mass_ray",
        ),
        (
            "_mul_jac_vec_kernel__locals__kernel_62a9a368_cuda_kernel_forward",
            "sonic_newton_jacobian_ray",
        ),
    ],
};

pub(super) struct Kernels<'a> {
    setup: Deployment<'a>,
    initial_products: &'a [PathBuf],
    convergence: Deployment<'a>,
    gradient_scatter: Deployment<'a>,
    force_transpose: Deployment<'a>,
    cooperative_search: Deployment<'a>,
    gradient_update: Deployment<'a>,
    row_update: Deployment<'a>,
    line_search: Deployment<'a>,
    ray: Deployment<'a>,
}

impl<'a> Kernels<'a> {
    pub(super) fn schedule<'work>(
        builds: &mut Builds<'work>,
        root: &'work Path,
        args: &'a NewtonInitArgs,
        output: &'work Path,
    ) -> impl FnOnce() -> Result<Self> + use<'a>
    where
        'a: 'work,
    {
        // Start the largest translation units first. Collection order below
        // still follows the dependencies checked by the replay.
        let gradient_scatter = builds.submit(move || {
            if args.warp_gradient {
                Deployment::warp_gradient(root, args, output)
            } else {
                Deployment::build(
                    root,
                    args,
                    output,
                    GRADIENT_SCATTER,
                    &args.pinned.reference_gradient_scatter,
                )
            }
        });
        let mut deploy = |program, references: &'a [PathBuf]| {
            builds.submit(move || Deployment::build(root, args, output, program, references))
        };
        let cooperative_search = deploy(
            COOPERATIVE_SEARCH,
            &args.pinned.reference_cooperative_search,
        );
        let ray = deploy(RAY, &args.pinned.reference_ray);
        let line_search = deploy(LINE_SEARCH, args.pinned.reference_line_search.as_slice());
        let row_update = deploy(ROW_UPDATE, args.pinned.reference_row_update.as_slice());
        let force_transpose = deploy(FORCE_TRANSPOSE, &args.pinned.reference_force_transpose);
        let setup = deploy(SETUP, &args.pinned.reference_setup);
        let gradient_update = deploy(
            GRADIENT_UPDATE,
            args.pinned.reference_gradient_update.as_slice(),
        );
        let convergence = deploy(CONVERGENCE, &args.pinned.reference_convergence);
        move || {
            let kernels = Self {
                setup: setup.finish()?,
                initial_products: &args.pinned.reference_initial_products,
                row_update: row_update.finish()?,
                ray: ray.finish()?,
                convergence: convergence.finish()?,
                gradient_scatter: gradient_scatter.finish()?,
                force_transpose: force_transpose.finish()?,
                cooperative_search: cooperative_search.finish()?,
                gradient_update: gradient_update.finish()?,
                line_search: line_search.finish()?,
            };
            kernels.check_products()?;
            Ok(kernels)
        }
    }

    fn check_products(&self) -> Result<()> {
        if let (Some(cubin), [_, solver, _]) = (&self.setup.cubin, self.setup.references) {
            machine_code::compare_entry_layout(
                solver,
                "_solve_skip_empty_efc_c41bbb12_cuda_kernel_forward",
                cubin,
                "sonic_newton_skip_empty",
            )?;
        }
        if let (Some(cubin), [_, solver, _]) = (&self.row_update.cubin, self.setup.references) {
            machine_code::compare_entry_layout(
                solver,
                "_zero_change_counters_1e273adc_cuda_kernel_forward",
                cubin,
                "sonic_newton_reset_row_changes",
            )?;
        }
        if let [scale, jacobian, rows] = self.initial_products {
            let ray_cubin = self
                .ray
                .cubin
                .as_ref()
                .context("missing sparse ray kernels")?;
            let row_cubin = self
                .row_update
                .cubin
                .as_ref()
                .context("missing row kernels")?;
            machine_code::compare_entry_layout(
                scale,
                "_inertia_scale__locals__kernel_7b89b123_cuda_kernel_forward",
                ray_cubin,
                "sonic_newton_inertia_scale",
            )?;
            machine_code::compare_entry_layout(
                jacobian,
                "_mul_jac_vec_kernel__locals__kernel_620be4de_cuda_kernel_forward",
                ray_cubin,
                "sonic_newton_initial_jacobian",
            )?;
            machine_code::compare_entry_layout(
                rows,
                "_update_constraint_efc__locals__kernel_514567f2_cuda_kernel_forward",
                row_cubin,
                "sonic_newton_initial_rows",
            )?;
        }
        Ok(())
    }

    pub(super) fn stage(&self, trace: &Path) -> Result<()> {
        for (path, name) in self.initial_products.iter().zip([
            "warp_initial_scale.cubin",
            "warp_initial_jacobian.cubin",
            "warp_initial_rows.cubin",
        ]) {
            fs::copy(path, trace.join(name))?;
        }
        self.setup.stage(
            trace,
            [
                "newton_setup.cubin",
                "warp_warm_start.cubin",
                "warp_solver.cubin",
                "warp_initialize_gradient.cubin",
            ],
        )?;
        self.gradient_scatter.stage(
            trace,
            [
                "gradient_scatter.cubin",
                "warp_initial_gradient.cubin",
                "warp_stable_gradient.cubin",
            ],
        )?;
        self.force_transpose.stage(
            trace,
            [
                "force_transpose.cubin",
                "warp_force_seed.cubin",
                "warp_force_transpose.cubin",
            ],
        )?;
        self.cooperative_search.stage(
            trace,
            [
                "cooperative_search.cubin",
                "warp_initial_search.cubin",
                "warp_stable_search.cubin",
            ],
        )
    }

    pub(super) fn append(&self, run: &mut Command, args: &NewtonInitArgs) {
        self.ray.append(run);
        self.line_search.append(run);
        if let Some(counter) = &args.row_counter {
            run.arg("--ordered-rows").arg(counter);
        }
        self.row_update.append(run);
        // Gradient reset compares the reference ABI at build time only.
        if let Some(cubin) = &self.gradient_update.cubin {
            run.arg(cubin);
        }
        if args.standalone_rollout || args.pinned.reference_hessian_update.is_some() {
            run.arg("--incremental-hessian");
        }
        if args.standalone_rollout || args.second_search {
            run.arg("--second-search");
        }
        self.convergence.append(run);
    }
}
