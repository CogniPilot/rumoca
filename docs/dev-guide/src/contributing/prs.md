# Pull Requests

Start with [SPEC_0025](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0025_PR_REVIEW_PROCESS.md)
and the [PR template](https://github.com/CogniPilot/rumoca/blob/main/.github/pull_request_template.md).
Use the same revision for the measurements, review and landing decision.

## Before Opening

- Give a minimal input, expected result and actual result. Explain which
  phase owns the change and cite the applicable specification.
- For a diagnostic, assert the specific code and source location.
  For a numerical change, state units, tolerances and the independent reference.
- Pass `cargo xtask verify quick` locally. Use `cargo xtask verify full`
  when the change can affect MSL behavior. Even the quick suite includes
  full MSL parity. [Testing and Quality Gates](./testing.md) lists the stages.
- Record your commands, results and any checks still outstanding.

## Commit Hygiene

Describe why the change is needed. Follow the
[per-commit DCO procedure](https://github.com/CogniPilot/rumoca/blob/main/CONTRIBUTING.md#license-and-sign-off)
and check every commit on the branch, including merges.

## Review Flow

A green local test is one part of the evidence. For the committed tip, run
the [pre-landing gate](https://github.com/CogniPilot/rumoca/blob/main/CONTRIBUTING.md#common-commands)
with coverage. Link its `GATE_OK` result and the approval for that exact SHA.
If the tip changes, those records belong to the old revision. Check the
hosted jobs and unresolved discussions before landing.

## Issues and Discussion

Bugs and feature requests: <https://github.com/CogniPilot/rumoca/issues>.
A minimal `.mo` reproduction (the
[playground](https://cognipilot.github.io/rumoca/) makes these easy to
verify) turns a vague report into a fixable one.
