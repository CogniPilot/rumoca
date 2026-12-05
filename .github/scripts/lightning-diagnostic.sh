#!/usr/bin/env bash
# Temporary diagnostic, for one CI run and then removed: where
# LightningSegmentedTransmissionLine's Sim time goes on this runner. Its
# flushed control (subnormals flushed in the run) took as long as the plain
# run on an Intel Xeon 6975P-C, so the time is either not subnormal
# arithmetic or not on the thread the flush covers. This runs the model's
# focused re-measure plain and flushed, sampling every rumoca-worker thread's
# CPU time, and where perf can be installed counts cycles and instructions
# over the whole run and profiles it, with the JIT's functions named. It
# never fails the job.
set -uo pipefail
MODEL=Modelica.Electrical.Analog.Examples.Lines.LightningSegmentedTransmissionLine
OUT=target/msl/lightning-diagnostic
mkdir -p "$OUT"
if ! grep -q "\"$MODEL\"" target/msl/results/msl_results.json 2>/dev/null; then
  echo "lightning-diagnostic: $MODEL is not on this shard"
  exit 0
fi
echo "lightning-diagnostic: runner $(grep -m1 'model name' /proc/cpuinfo | cut -d: -f2-), $(nproc) CPUs"

PERF=""
if sudo -n true 2>/dev/null \
  && timeout 180 sudo apt-get install -y -qq linux-tools-common "linux-tools-$(uname -r)" > /dev/null 2>&1 \
  && command -v perf > /dev/null; then
  sudo sysctl -q kernel.perf_event_paranoid=-1 || true
  PERF=perf
fi
echo "lightning-diagnostic: perf ${PERF:-unavailable}"

worker_pids() { pgrep -x 'rumoca-(sim-)?worker' || true; }
TICKS=$(getconf CLK_TCK 2> /dev/null || echo 100)

# Every 2 s, each rumoca-worker thread: time, tid, name, utime and stime in
# clock ticks (CLK_TCK per second), and the CPU it last ran on.
sample_threads() {
  while sleep 2; do
    for pid in $(worker_pids); do
      for task in /proc/"$pid"/task/*; do
        [ -r "$task/stat" ] || continue
        rest=$(sed -E 's/^[0-9]+ \((.*)\) /\1\t/' "$task/stat") || continue
        name=${rest%%$'\t'*}
        fields=${rest#*$'\t'}
        # After the name: state is field 3, utime 14, stime 15, processor 39.
        set -- $fields
        echo "$(date +%s) pid=$pid tid=${task##*/} name=${name// /_} utime=${12} stime=${13} cpu=${37}"
      done
    done
  done
}

# From the worker's Sim 'started' event to its 'completed' event (or its
# exit), count cycles and instructions over the whole run, and profile its
# first 30 s. PERF_BUILDID_DIR (set in run) makes cranelift-jit write
# /tmp/perf-<pid>.map, so the profile names the JIT-compiled functions.
profile_run() {
  local label=$1
  local waited=0
  local progress="$OUT/$label/model_worker/*/progress.jsonl"
  until grep -qs '"phase":"Sim","event":"started"' $progress; do
    sleep 2
    waited=$((waited + 2))
    [ "$waited" -lt 400 ] || return 0
  done
  echo "Sim started after ${waited} s; profiling" > "$OUT/perf-start-$label.txt"
  local pid
  pid=$(worker_pids | head -1)
  [ -n "$pid" ] || return 0
  # perf stat counts the worker for as long as its command runs: a wait for
  # the Sim 'completed' event or the worker's exit.
  local until_done="$OUT/until-sim-done-$label.sh"
  cat > "$until_done" << WAIT
#!/usr/bin/env bash
until grep -qs '"phase":"Sim","event":"completed"' $progress || ! kill -0 $pid 2> /dev/null; do
  sleep 1
done
WAIT
  chmod +x "$until_done"
  sudo perf stat -e task-clock,cycles,instructions,branch-misses,context-switches \
    -p "$pid" -o "$OUT/perf-stat-$label.txt" -- "$until_done" &
  local stat=$!
  sudo perf record -F 499 -g -p "$pid" -o "$OUT/perf-$label.data" -- sleep 30 > /dev/null 2>&1
  wait "$stat"
  sudo perf report -i "$OUT/perf-$label.data" --force --stdio --no-children --sort comm,dso,symbol 2> /dev/null \
    | grep -v '^#' | grep -v '^$' | head -60 > "$OUT/perf-report-$label.txt"
  ls /tmp/perf-*.map > /dev/null 2>&1 \
    && echo "perf maps: $(cat /tmp/perf-*.map | wc -l) JIT functions" >> "$OUT/perf-start-$label.txt"
}

run() {
  local label=$1
  local waited=0
  until grep -qs '"phase":"Sim","event":"started"' "$OUT/$label"/model_worker/*/progress.jsonl; do
    sleep 2
    waited=$((waited + 2))
    [ "$waited" -lt 400 ] || return 0
  done
  echo "lightning-diagnostic: $label Sim started after ${waited} s; profiling" > "$OUT/perf-start-$label.txt"
  local pid
  pid=$(worker_pids | head -1)
  [ -n "$pid" ] || return 0
  sudo perf stat -e task-clock,cycles,instructions,cache-misses,branch-misses,context-switches \
    -p "$pid" -- sleep 20 > "$OUT/perf-stat-$label.txt" 2>&1
  pid=$(worker_pids | head -1)
  [ -n "$pid" ] || return 0
  sudo perf record -F 499 -g -p "$pid" -o "$OUT/perf-$label.data" -- sleep 20 > /dev/null 2>&1 \
    && sudo perf report -i "$OUT/perf-$label.data" --stdio --no-children --sort comm,dso,symbol 2> /dev/null \
      | grep -v '^#' | grep -v '^$' | head -60 > "$OUT/perf-report-$label.txt"
}

run() {
  local label=$1
  shift
  export PERF_BUILDID_DIR="$OUT/buildid"
  mkdir -p "$PERF_BUILDID_DIR"
  sample_threads > "$OUT/threads-$label.log" &
  local sampler=$!
  local profiler=""
  if [ -n "$PERF" ]; then
    profile_run "$label" &
    profiler=$!
  fi
  timeout 600 cargo xtask verify msl-parity --results-dir "$OUT/$label" \
    --sim-match-exact --sim-match "$MODEL" --raise-stage Sim=3 \
    --no-remote-quality-baseline --allow-unmeasured-parity --no-omc-reference "$@" \
    --prebuilt-test-binary "$PWD/result-msl-artifacts/bin/msl_tests" \
    --prebuilt-model-worker "$PWD/result-msl-artifacts/bin/rumoca-worker" \
    --prebuilt-sim-worker "$PWD/result-msl-artifacts/bin/rumoca-sim-worker" \
    --stage-parallelism 1 --sim-parallelism 1 \
    --sim-worker-memory-mb 2048 --sim-total-memory-mb 6144 --budget-profile ci \
    > "$OUT/$label.log" 2>&1
  echo "lightning-diagnostic: $label exit $?"
  kill "$sampler" 2> /dev/null
  [ -n "$profiler" ] && wait "$profiler"
  jq -r --arg m "$MODEL" '.model_results[] | select(.model_name == $m)
    | "lightning-diagnostic: \($m | split(".") | last) '"$label"': sim_status=\(.sim_status) steps=\(.sim_settings.steps) sim_run_seconds=\(.sim_run_seconds)"' \
    "$OUT/$label/msl_results.json" 2> /dev/null || echo "lightning-diagnostic: $label wrote no row"
  # Each thread's CPU seconds over the run (last sample), busiest first.
  awk -v ticks="$TICKS" '{for (i = 2; i <= NF; i++) { split($i, kv, "="); f[kv[1]] = kv[2] }
        key = f["pid"] "/" f["tid"] " " f["name"]; cpu[key] = (f["utime"] + f["stime"]) / ticks }
       END { for (k in cpu) printf "%8.1f s  %s\n", cpu[k], k }' "$OUT/threads-$label.log" \
    | sort -rn | head -12 | sed "s/^/lightning-diagnostic: $label thread /"
  for f in "$OUT/perf-start-$label.txt" "$OUT/perf-stat-$label.txt" "$OUT/perf-report-$label.txt"; do
    [ -s "$f" ] && sed "s/^/lightning-diagnostic: $label $(basename "$f" .txt): /" "$f"
  done
}

run plain
run flushed --flush-subnormals-timing-only
exit 0
