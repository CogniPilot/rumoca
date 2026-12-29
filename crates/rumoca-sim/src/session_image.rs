//! A prepared interactive scenario contains a checked FMI model, never a running solver.
use crate::{SimOptions, SimSolverMode, SimulationDiagnosticError, SimulationSession};
use rumoca_eval_solve::fmi_wire::{decode_fmi_capsule, encode_retained_fmi_capsule};
use sha2::{Digest, Sha256};

// Changing the profile or wire contract requires a new image version.
const HEADER: &[u8] = concat!("RUMSIM\0\x01", env!("CARGO_PKG_VERSION"), "\0").as_bytes();

const RK4_HEADER: &[u8] = concat!("RUMSIM\0\x02", env!("CARGO_PKG_VERSION"), "\0").as_bytes();

fn options(step: Option<f64>) -> Result<SimOptions, SimulationDiagnosticError> {
    let mut opts = SimOptions {
        t_start: 0.,
        t_end: 86400.,
        solver_mode: SimSolverMode::RkLike,
        ..SimOptions::default()
    };
    if let Some(step) = step {
        if !step.is_finite() || step <= 0. {
            return Err(invalid("Invalid interactive integration step"));
        }
        opts.solver_mode = SimSolverMode::FixedStep;
        opts.backend_options = Some(crate::fixed_step_backend_options(step, 4));
    }
    Ok(opts)
}

fn invalid(reason: impl ToString) -> SimulationDiagnosticError {
    SimulationDiagnosticError::RuntimePreparation {
        message: reason.to_string(),
        span: None,
    }
}

impl SimulationSession {
    /// Prepare a trusted build artifact after checking its default initialization.
    /// Platforms use their own native execution backend and the same RK session profile.
    pub fn prepare_image(dae: &rumoca_ir_dae::Dae) -> Result<Vec<u8>, SimulationDiagnosticError> {
        Self::prepare_interactive_image(dae, None)
    }

    /// Preserve a scene's optional fixed RK4 step, independent of the display interval.
    pub fn prepare_interactive_image(
        dae: &rumoca_ir_dae::Dae,
        step: Option<f64>,
    ) -> Result<Vec<u8>, SimulationDiagnosticError> {
        let opts = options(step)?;
        let model = Self::prepare_component(dae, &opts)?;
        let root = model.replay_root().ok_or_else(|| {
            invalid(
                "The scene needs source diagnostics. Open the Modelica source for this simulation.",
            )
        })?;
        // A structurally valid model can still contradict its fixed starts at t = 0.
        Self::from_prepared_component(model.into_component(), opts)?;
        let payload = encode_retained_fmi_capsule(&root).map_err(invalid)?;
        let mut image = Vec::with_capacity(HEADER.len() + 40 + payload.len());
        image.extend_from_slice(if step.is_some() { RK4_HEADER } else { HEADER });
        let start = image.len();
        image.extend_from_slice(&[0; 32]);
        if let Some(step) = step {
            image.extend_from_slice(&step.to_le_bytes());
        }
        image.extend_from_slice(&payload);
        let digest = Sha256::digest(&image[start + 32..]);
        image[start..start + 32].copy_from_slice(&digest);
        Ok(image)
    }

    /// Start an independent session. The digest detects damaged files. The caller
    /// selects the trusted build and verifies its association with the scenario.
    pub fn from_image(image: &[u8]) -> Result<Self, SimulationDiagnosticError> {
        let (opts, model) = Self::checked_component(image)?;
        Self::from_prepared_component(model, opts)
    }

    /// Inspect the checked Solve problem of a trusted scenario without starting a
    /// session or compiling executable code. The caller still verifies placement.
    pub fn inspect_image<T>(
        image: &[u8],
        inspect: impl FnOnce(&rumoca_ir_solve::SolveProblem) -> T,
    ) -> Result<T, SimulationDiagnosticError> {
        Self::inspect_model(image, |model| inspect(&model.problem))
    }

    /// Inspect the checked model including its pure-call owners. Neither the
    /// model nor its executable session escapes the scoped inspection.
    pub fn inspect_model<T>(
        image: &[u8],
        inspect: impl FnOnce(&rumoca_ir_solve::SolveModel) -> T,
    ) -> Result<T, SimulationDiagnosticError> {
        let (_, model) = Self::checked_component(image)?;
        Ok(inspect(model.runtime_view().model()))
    }

    fn checked_component(
        image: &[u8],
    ) -> Result<(SimOptions, rumoca_ir_solve::fmi::FmiComponent), SimulationDiagnosticError> {
        let (step, payload) = Self::checked_payload(image)?;
        Ok((
            options(step)?,
            decode_fmi_capsule(payload).map_err(invalid)?,
        ))
    }

    fn checked_payload(image: &[u8]) -> Result<(Option<f64>, &[u8]), SimulationDiagnosticError> {
        let fixed = image.starts_with(RK4_HEADER);
        let (digest, payload) = image
            .strip_prefix(if fixed { RK4_HEADER } else { HEADER })
            .and_then(|data| data.split_at_checked(32))
            .ok_or_else(|| invalid("Unknown or incompatible simulation image"))?;
        if digest != &Sha256::digest(payload)[..] {
            return Err(invalid("Damaged simulation image"));
        }
        if fixed {
            let (bytes, body) = payload
                .split_first_chunk::<8>()
                .ok_or_else(|| invalid("Missing interactive integration step"))?;
            Ok((Some(f64::from_le_bytes(*bytes)), body))
        } else {
            Ok((None, payload))
        }
    }

    /// Emit the same checked component with the browser backend's complete program
    /// inventory. A site can run this once at build time for each prepared scene.
    #[cfg(all(
        feature = "precompiled-runtime",
        target_arch = "wasm32",
        feature = "solver-rk45"
    ))]
    pub fn precompile_image(image: &[u8]) -> Result<Vec<u8>, SimulationDiagnosticError> {
        let (step, payload) = Self::checked_payload(image)?;
        let component = decode_fmi_capsule(payload).map_err(invalid)?;
        let digest: [u8; 32] = Sha256::digest(image).into();
        crate::precompiled_runtime::browser::export_component(
            component,
            options(step)?,
            (digest, step),
        )
    }

    /// Inspect the replayed Solve model after verifying the scene identity.
    /// The result is returned only when binding and initialization succeed.
    #[cfg(all(
        feature = "precompiled-runtime",
        target_arch = "wasm32",
        feature = "solver-rk45"
    ))]
    pub fn from_precompiled_image_with_inspection<R>(
        bytes: &[u8],
        image_digest: &[u8],
        report: impl Fn(&'static str) + 'static,
        inspect: impl FnOnce(&rumoca_ir_solve::SolveModel) -> R,
    ) -> Result<(Self, R), SimulationDiagnosticError> {
        crate::precompiled_runtime::browser::load(
            bytes,
            |(digest, step): ([u8; 32], Option<f64>)| {
                if digest != image_digest {
                    return Err(invalid("The browser product belongs to another scene"));
                }
                options(step)
            },
            report,
            inspect,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_compile::compile::{Session, SessionConfig};

    #[test]
    fn contradictory_telemetry_start_prevents_publication() {
        let mut compiler = Session::new(SessionConfig::default());
        compiler
            .add_document(
                "Telemetry.mo",
                r#"
            model Telemetry
              input Real command = 18.64;
              output Real thrust(start=0, fixed=true);
              Real speed(start=0, fixed=true);
            equation
              thrust = command;
              der(speed) = thrust;
            end Telemetry;
        "#,
            )
            .unwrap();
        let model = compiler.compile_model("Telemetry").unwrap();
        let error = SimulationSession::prepare_image(&model.dae).unwrap_err();
        assert!(error.to_string().contains("initial"), "{error}");
    }

    #[test]
    fn interactive_rk4_step_is_verified_and_replayed() {
        let mut compiler = Session::new(SessionConfig::default());
        compiler
            .add_document(
                "Decay.mo",
                "model Decay Real x(start=1,fixed=true); equation der(x)=-x; end Decay;",
            )
            .unwrap();
        let model = compiler.compile_model("Decay").unwrap();
        for invalid in [f64::NAN, f64::INFINITY, 0., -0.1] {
            assert!(
                SimulationSession::prepare_interactive_image(&model.dae, Some(invalid)).is_err()
            );
        }
        let mut image =
            SimulationSession::prepare_interactive_image(&model.dae, Some(0.5)).unwrap();
        let mut session = SimulationSession::from_image(&image).unwrap();
        session.advance_to(0.5).unwrap();
        let rk4 = 1. - 0.5 + 0.125 - 0.125 / 6. + 0.0625 / 24.;
        assert!((session.get("x").unwrap().unwrap() - rk4).abs() < 1e-12);
        image[RK4_HEADER.len() + 32] ^= 1;
        assert!(SimulationSession::from_image(&image).is_err());
    }

    #[test]
    fn inspection_sees_the_checked_placement_without_starting_a_session() {
        let mut compiler = Session::new(SessionConfig::default());
        compiler
            .add_document(
                "Motion.mo",
                "model Motion Real x(start=1,fixed=true); equation der(x)=-x; end Motion;",
            )
            .unwrap();
        let model = compiler.compile_model("Motion").unwrap();
        for step in [None, Some(0.02)] {
            let mut image = SimulationSession::prepare_interactive_image(&model.dae, step).unwrap();
            let rows = SimulationSession::inspect_image(&image, |problem| {
                problem.continuous.derivative_rhs.nodes.len()
            })
            .unwrap();
            assert!(rows > 0);
            image.pop();
            assert!(
                SimulationSession::inspect_image(&image, |_| panic!("invalid image was inspected"))
                    .is_err()
            );
        }
    }

    #[test]
    fn independent_images_keep_starts_commands_and_reset() {
        let mut compiler = Session::new(SessionConfig::default());
        compiler.add_document("Mover.mo", "model Mover input Real speed=1; Real x(start=4,fixed=true); equation der(x)=speed; end Mover;").unwrap();
        let model = compiler.compile_model("Mover").unwrap();
        let image = SimulationSession::prepare_image(&model.dae).unwrap();
        let mut player = SimulationSession::from_image(&image).unwrap();
        let other = SimulationSession::from_image(&image).unwrap();
        player.set_input("speed", 3.).unwrap();
        player.advance_to(0.5).unwrap();
        assert!((player.get("x").unwrap().unwrap() - 5.5).abs() < 1e-9);
        assert_eq!(other.get("x").unwrap(), Some(4.));
        player.reset(0.).unwrap();
        assert_eq!(player.get("x").unwrap(), Some(4.));
        assert!(SimulationSession::from_image(&image[..image.len() - 1]).is_err());
        assert!(SimulationSession::from_image(&[0; 64]).is_err());
    }
}
