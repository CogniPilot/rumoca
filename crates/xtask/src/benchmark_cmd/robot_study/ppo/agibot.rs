// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Seeded SONIC 089 flat velocity tracking, with the G1 flat learner preset.

use super::{Fixture, Pair, setup::Learner};
use crate::benchmark_cmd::robot_study::native::artifacts;
use anyhow::{Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

// Only width-independent solver binaries. Each case recreates the model trace,
// seeded trajectories, initial policy and live-width frozen deployment.
const SOLVER: &[&str] = &[
    "boxes/convex_gjk.cubin",
    "frames/actuation.cubin",
    "frames/body.cubin",
    "frames/broadphase.cubin",
    "frames/center.cubin",
    "frames/euler.cubin",
    "frames/geometry.cubin",
    "frames/inertia.cubin",
    "frames/inertial.cubin",
    "frames/kinematics.cubin",
    "frames/mass.cubin",
    "inertia/inertia_abi.cubin",
    "linear/microduck_policy.cubin",
    "linear/policy_actor.cubin",
    "linear/signals/generated/policy_signals_layout.toml",
    "linear/signals/policy_signals.cubin",
    "linear/signals/policy_signals_bridge.cubin",
    "linear/update/policy_update.cubin",
    "linear/update24/policy_update.cubin",
    "radix/librumoca_radix.so",
    "radix/radix_sort.cubin",
];

pub(super) struct Sonic<'a> {
    f: &'a Fixture<'a>,
    learner: Learner,
    binned: PathBuf,
    solver: PathBuf,
}

impl<'a> Sonic<'a> {
    pub(super) fn build(f: &'a Fixture<'a>) -> Result<Self> {
        let model = Self {
            f,
            learner: f.learner()?,
            binned: f.binned()?,
            solver: artifacts(f.ctx, "ppo-agibot", SOLVER, |dir| Self::solver(f, dir))?,
        };
        let ctx = f.ctx;
        model.stages()?;
        let frozen = ctx.out.join("frozen");
        let mut first = model.native(&frozen, None);
        first.arg("--mjlab-samples").arg("1");
        ctx.exec(&mut first, "ppo-freeze.log")?;
        f.fingerprints(&[
            &ctx.out.join("stages/reference.npz"),
            &model.solver.join("boxes/convex_gjk.cubin"),
            &model.solver.join("inertia/inertia_abi.cubin"),
            &frozen.join("signals/policy_signals.cubin"),
            &model.learner.policy.join("mlp.cubin"),
            &model.learner.cublas,
        ])?;
        Ok(model)
    }

    fn oracle(f: &Fixture<'_>, cmd: &mut Command) {
        cmd.arg(f.refs.join("mjlab/.venv/bin/python"))
            .arg(f.refs.join("a3-089-assets/a3_089_rigid_foot_loop.xml"));
    }

    fn solver(f: &Fixture<'_>, path: &Path) -> Result<()> {
        let ctx = f.ctx;
        for (kind, dir) in [
            ("cuda-radix", "radix"),
            ("cuda-sonic-free-prefix", "frames"),
            ("cuda-policy-actor", "linear"),
        ] {
            ctx.exec(&mut f.dev(kind, &path.join(dir)), &format!("ppo-{dir}.log"))?;
        }
        let mut inertia = f.verify("cuda-sonic-inertia");
        inertia
            .arg(&ctx.compiler)
            .arg(&ctx.msl)
            .arg(path.join("inertia"))
            .arg("--arch")
            .arg(&ctx.machine.arch)
            .arg("--toolkit-lib")
            .arg(ctx.external.ppo_toolkit_lib.as_ref().unwrap_or(&f.lib))
            .arg("--compact-inertia");
        ctx.exec(&mut inertia, "ppo-inertia.log")?;
        let mut boxes = f.dev("cuda-sonic-newton-init", &path.join("boxes"));
        boxes.args([
            "--check",
            "--live-convex-gjk",
            "--convex-local-bytes",
            "128",
            "--compare-convex-boxes",
        ]);
        Self::oracle(f, &mut boxes);
        ctx.exec(&mut boxes, "ppo-boxes.log")
    }

    fn newton(&self, output: &Path) -> Command {
        let out = &self.solver;
        let mut cmd = self.f.dev("cuda-sonic-newton-init", output);
        cmd.args(["--check", "--gradient", "--search", "--resident-hessian"])
            .arg("--radix")
            .arg(out.join("radix"))
            .arg("--binned")
            .arg(&self.binned)
            .arg("--euler-build")
            .arg(out.join("frames"))
            .arg("--euler-inertia")
            .arg(out.join("inertia/inertia_abi.cubin"))
            .args([
                "--live-actuation",
                "--live-dynamics",
                "--live-contact-rows",
                "--live-contact-jacobian",
                "--live-contact-allocation",
                "--live-collision-geometry",
                "--live-contact-publication",
                "--live-constraint-prefix",
                "--standalone-rollout",
                "--convex-cubin",
            ])
            .arg(out.join("boxes/convex_gjk.cubin"))
            .args([
                "--scatter-capacity",
                "4096",
                "8192",
                "1024",
                "--warp-gradient",
                "--direct-scatter",
                "--packed-mass-gather",
                "--warp-contact-pack",
                "--fused-scatter",
                "--cache-search-panels",
            ]);
        cmd
    }

    // The trace provides model constants and the 32-world task geometry.
    // Measured trials always integrate their own trajectories on the device.
    fn stages(&self) -> Result<()> {
        let ctx = self.f.ctx;
        let mut cmd = self.newton(&ctx.out.join("stages"));
        cmd.arg("--policy-build")
            .arg(self.solver.join("linear"))
            .args([
                "--ppo-epochs",
                "5",
                "--rollout-samples",
                "1",
                "--rollout-worlds",
                "32",
                "--rollout-decisions",
                "24",
                "--compare-implicitfast",
                "--compare-warp",
            ]);
        Self::oracle(self.f, &mut cmd);
        ctx.exec(&mut cmd, "ppo-implicitfast.log")
    }

    fn native(&self, output: &Path, capture: Option<&Path>) -> Command {
        let out = &self.f.ctx.out;
        let mut cmd = self.newton(output);
        cmd.arg("--replay-stages")
            .arg(out.join("stages"))
            .arg("--trace")
            .arg(out.join("stages/reference.npz"))
            .arg("--mjlab-update")
            .arg(&self.learner.policy)
            .arg(&self.learner.initial)
            .arg(&self.learner.cublas)
            .args(["--mjlab-updates", "2", "--compare-nondeterministic"])
            // The live contact Jacobian is rebuilt locally. Freeze and verify the same deployment.
            .arg("--mjlab-live-worlds")
            .arg(self.f.worlds.to_string());
        if let Some(recording) = capture {
            cmd.arg("--mjlab-check-sampling")
                .arg(recording)
                .arg("--mjlab-measured-build")
                .arg(out.join("frozen"));
        }
        cmd
    }

    fn reference(&self, pair: &Pair) -> Command {
        let signals = self.f.ctx.out.join("frozen/signals/policy_signals.cubin");
        let mut cmd = self.f.mjlab(&signals);
        cmd.arg("--worlds")
            .arg(self.f.worlds.to_string())
            .args(["--updates", "2", "--seed"])
            .arg(pair.seed.to_string());
        cmd
    }

    pub(super) fn acquire(&self, pair: &Pair) -> Result<()> {
        let ctx = self.f.ctx;
        let recordings = ctx.out.join(&pair.logs).join("replays");
        fs::create_dir(&recordings)?;
        let warp = recordings.join("warp");
        ctx.exec(
            self.reference(pair)
                .args(["--repeats", "1", "--capture-sampling"])
                .arg(&warp),
            &pair.log("capture"),
        )?;
        for order in ["warp-first", "rumoca-first"] {
            let mut mjlab = self.reference(pair);
            mjlab.args(["--repeats", "5", "--preallocate-adam"]);
            let mut native = self.native(&pair.tapes.path().join(order), Some(&warp));
            native.args(["--mjlab-samples", "5"]);
            let ref_log = pair.log(&format!("{order}-mjlab"));
            if order == "warp-first" {
                ctx.exec(&mut mjlab, &ref_log)?;
            }
            ctx.exec(&mut native, &pair.log(order))?;
            if order == "rumoca-first" {
                ctx.exec(&mut mjlab, &ref_log)?;
            }
        }
        self.check(pair, &recordings)
    }

    fn check(&self, pair: &Pair, recordings: &Path) -> Result<()> {
        let ctx = self.f.ctx;
        let path = |name: &str| pair.tapes.path().join(name);
        for name in ["rumoca", "rumoca-repeat"] {
            let mut cmd = self.native(
                &path(&format!("build-{name}")),
                Some(&recordings.join("warp")),
            );
            cmd.args(["--mjlab-samples", "1", "--mjlab-record-live"])
                .arg(path(name));
            ctx.exec(&mut cmd, &pair.log(name))?;
            fs::rename(path(name).join("nondeterministic"), recordings.join(name))?;
        }
        ctx.exec(
            self.reference(pair)
                .args(["--repeats", "1", "--capture-sampling"])
                .arg(recordings.join("warp-repeat")),
            &pair.log("capture-repeat"),
        )?;
        let mut check = self.f.verify("training-drift");
        check
            .arg(path("rumoca/deterministic"))
            .arg(path("rumoca-repeat/deterministic"));
        let report = pair.log("ordered-repeat");
        ctx.exec(&mut check, &report)?;
        let text = fs::read_to_string(ctx.out.join(report))?;
        let mut rows = text.lines().skip(1).peekable();
        ensure!(
            rows.peek().is_some() && rows.all(|row| row.split('\t').nth(7) == Some("0")),
            "ordered AgiBot repeat differs"
        );
        Ok(())
    }
}
