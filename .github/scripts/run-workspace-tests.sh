#!/usr/bin/env bash
set -u

export CARGO_TERM_COLOR=never
export NEXTEST_STATUS_LEVEL=fail
export NEXTEST_FINAL_STATUS_LEVEL=fail

if [[ -z ${GITHUB_STEP_SUMMARY:-} ]]; then
  exec "$@"
fi

log=$(mktemp) || exec "$@"
trap 'rm -f -- "$log"' EXIT

"$@" 2>&1 | tee "$log"
# The test command determines the check result, even if recording its output fails.
status=${PIPESTATUS[0]}
if (( status == 0 )); then
  exit 0
fi

{
  printf '### Workspace tests failed\n\nOpen the workspace-test step for the complete output.\n\n'
  awk '
    function record_failure(line) {
      if (seen[line]++) return
      failures++
      if (failures <= 12) printf "    %.400s\n", line
    }
    { sub(/\r$/, "") }
    /^[[:space:]]+(FAIL|TIMEOUT|ABORT|EXECFAIL|SIG[A-Z0-9]+)[[:space:]]+\[/ {
      # Ignore timing and progress counters so the final recap deduplicates.
      sub(/^[[:space:]]+/, "")
      result = $1
      sub(/^[^ ]+[[:space:]]+\[[^]]*\][[:space:]]+/, "")
      sub(/^\([0-9]+\/[0-9]+\)[[:space:]]+/, "")
      record_failure(result " " $0)
    }
    /^test .* \.\.\. FAILED$/ { record_failure($0) }
    /^[[:space:]]+Summary[[:space:]]+\[/ {
      sub(/^[[:space:]]+/, "")
      summary = $0
    }
    /^error(\[[^]]+\])?: / && first_error == "" { first_error = $0 }
    END {
      if (failures > 12) printf "    … %d more failures\n", failures - 12
      if (summary != "") printf "    %.400s\n", summary
      if (!failures && first_error != "") printf "    %.400s\n", first_error
      if (!failures && first_error == "") print "No failed test name was recorded."
    }
  ' "$log"
} >> "$GITHUB_STEP_SUMMARY"

exit "$status"
