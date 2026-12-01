//! MLS 3.7 Appendix B: an event iteration ends in a consistent set of
//! relation sides. A relation can sit on its switching surface at an event:
//! its expression is zero to rounding with either side assigned, no side is
//! self-consistent, and the coordinate is the same under both. The iteration
//! then keeps the side it has (SPEC_0044 ME-EVENT-008).
//!
//! The thyristor bridge below reaches such an instant near t = 0.098, where a
//! thyristor's current and voltage are both zero. Whether a run lands on it
//! depends only on where the integrator's steps fall, so the end time decides:
//! the default run to t = 15 used to miss it, and runs to 0.11 or 0.2 were
//! refused with "event condition equations did not converge with fixed pre".

use std::process::Command;

use tempfile::tempdir;

const MODEL: &str = "Modelica.Electrical.PowerConverters.Examples.ACDC.RectifierBridge2mPulse\
                     .ThyristorBridge2mPulse_DC_Drive";

#[test]
fn a_relation_on_its_switching_surface_does_not_refuse_the_event() {
    let root = super::native_linear_solve::msl_root().expect("the required MSL fixture exists");
    let dir = tempdir().expect("tempdir");
    for t_end in ["0.11", "0.2"] {
        let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
            .arg("sim")
            .arg(root.join("Modelica 4.1.0/package.mo"))
            .args(["-m", MODEL, "--source-root"])
            .arg(&root)
            .args(["--t-end", t_end, "-o"])
            .arg(dir.path().join("out.csv"))
            .current_dir(dir.path())
            .output()
            .expect("run rumoca");
        assert!(
            output.status.success(),
            "to t = {t_end}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}
