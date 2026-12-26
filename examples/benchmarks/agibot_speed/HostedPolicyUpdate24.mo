// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within;
model HostedPolicyUpdate24 "One uninterrupted 24-decision update"
  extends HostedPolicyUpdate(final decisions = 24);
end HostedPolicyUpdate24;
