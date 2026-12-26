//! A prepared interactive scenario contains a checked FMI model, never a running solver.
use crate::{SimOptions, SimSolverMode, SimulationDiagnosticError, SimulationSession};
use rumoca_eval_solve::fmi_wire::{decode_fmi_capsule, encode_retained_fmi_capsule};
use sha2::{Digest, Sha256};

// Changing the profile or wire contract requires a new image version.
const HEADER: &[u8] = concat!("RUMSIM\0\x01", env!("CARGO_PKG_VERSION"), "\0").as_bytes();

fn options() -> SimOptions {
    SimOptions {
        t_start: 0.,
        t_end: 86400.,
        solver_mode: SimSolverMode::RkLike,
        ..SimOptions::default()
    }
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
        let model = Self::prepare_component(dae, &options())?;
        let root = model.replay_root().ok_or_else(|| {
            invalid(
                "The scene needs source diagnostics. Open the Modelica source for this simulation.",
            )
        })?;
        // A structurally valid model can still contradict its fixed starts at t = 0.
        Self::from_prepared_component(model.into_component(), options())?;
        let payload = encode_retained_fmi_capsule(&root).map_err(invalid)?;
        let mut image = Vec::with_capacity(HEADER.len() + 32 + payload.len());
        image.extend_from_slice(HEADER);
        image.extend_from_slice(&Sha256::digest(&payload));
        image.extend_from_slice(&payload);
        Ok(image)
    }

    /// Start an independent session. The digest detects damaged files. The caller
    /// selects the trusted build and verifies its association with the scenario.
    pub fn from_image(image: &[u8]) -> Result<Self, SimulationDiagnosticError> {
        let (digest, payload) = image
            .strip_prefix(HEADER)
            .and_then(|data| data.split_at_checked(32))
            .ok_or_else(|| invalid("Unknown or incompatible simulation image"))?;
        if digest != &Sha256::digest(payload)[..] {
            return Err(invalid("Damaged simulation image"));
        }
        let model = decode_fmi_capsule(payload).map_err(invalid)?;
        Self::from_prepared_component(model, options())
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
