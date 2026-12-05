//! Which requests this worker runs: its own protocol, and a subnormal flush
//! only for a timing-only request that asks for no artifact. Shared by the
//! one-shot and daemon modes.

use rumoca_worker::{MODEL_WORKER_PROTOCOL_VERSION, ModelWorkerRequest};

/// A request this worker runs, given whether it was started with
/// `--flush-subnormals`.
pub(crate) fn validate_request(
    request: &ModelWorkerRequest,
    flush_subnormals: bool,
) -> Result<(), String> {
    validate_request_protocol(request)?;
    if request.timing_only && (request.emit_json || request.emit_modelica) {
        return Err("a timing-only request writes no IR artifact".to_string());
    }
    rumoca_worker::subnormal_flush::flush_decision(flush_subnormals, request.timing_only)
        .map(|_| ())
}

fn validate_request_protocol(request: &ModelWorkerRequest) -> Result<(), String> {
    if request.protocol_version == MODEL_WORKER_PROTOCOL_VERSION {
        return Ok(());
    }
    Err(format!(
        "unsupported model worker protocol {}; expected {}",
        request.protocol_version, MODEL_WORKER_PROTOCOL_VERSION
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::worker_tests::simulation_request;

    #[test]
    fn request_protocol_check_is_shared_by_one_shot_and_daemon_modes() {
        let mut request = simulation_request("Modelica.Test.Examples.Protocol");
        assert!(validate_request(&request, false).is_ok());
        request.protocol_version -= 1;
        assert_eq!(
            validate_request(&request, false).unwrap_err(),
            format!(
                "unsupported model worker protocol {}; expected {}",
                MODEL_WORKER_PROTOCOL_VERSION - 1,
                MODEL_WORKER_PROTOCOL_VERSION
            )
        );
    }

    /// A timing-only request asks for no IR artifact, and the flush is taken
    /// only by a timing-only request.
    #[test]
    fn a_timing_only_request_asks_for_no_artifact_and_alone_takes_the_flush() {
        let mut request = simulation_request("Modelica.Test.Examples.TimingOnly");
        assert!(validate_request(&request, false).is_ok());
        assert!(
            validate_request(&request, true)
                .unwrap_err()
                .contains("accepted only for a timing-only request")
        );
        request.timing_only = true;
        assert!(validate_request(&request, false).is_ok());
        assert_eq!(
            validate_request(&request, true).is_ok(),
            cfg!(target_arch = "x86_64")
        );
        request.emit_json = true;
        assert_eq!(
            validate_request(&request, false).unwrap_err(),
            "a timing-only request writes no IR artifact"
        );
    }
}
