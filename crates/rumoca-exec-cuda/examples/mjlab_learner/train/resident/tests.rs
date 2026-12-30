// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Phase, Result, STEPS};

#[test]
fn steps_cannot_be_skipped_or_reused() -> Result<()> {
    for phase in [Phase::Idle, Phase::Ready(STEPS), Phase::Failed] {
        assert!(phase.poll().is_err());
        assert!(phase.pending().is_err());
    }
    for i in 0..STEPS {
        assert_eq!(Phase::Ready(i).poll()?, i);
        assert!(Phase::Ready(i).pending().is_err());
        assert!(Phase::Awaiting(i).poll().is_err());
        assert_eq!(Phase::Awaiting(i).pending()?, i);
    }
    Ok(())
}
