-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 CogniPilot Foundation.
-- Nsight Systems SQLite export, --cuda-graph-trace=node.
-- Select the last graph-bearing interval between synchronizations in each process.
-- With --default-warp-control the last Warp interval uses NONE. Omit that
-- option to audit the deterministic ALL sample used for bitwise comparison.
-- For --rollout-decisions 24, pass -cmd '.parameter set :agibot_decisions 24'
-- to sqlite3. Check the requested horizon independently of the trace.
CREATE TEMP TABLE hosted_config (decisions INTEGER NOT NULL CHECK(decisions IN (6, 24)));
INSERT INTO hosted_config VALUES (coalesce(:agibot_decisions, 6));

CREATE TEMP VIEW hosted_submissions AS
WITH api AS (
  SELECT globalTid >> 24 AS pid, correlationId AS launch, start, end,
         value LIKE '%GraphLaunch%' AS submitted,
         sum(value LIKE '%Synchronize%') OVER (PARTITION BY globalTid >> 24 ORDER BY start) AS sample
  FROM CUPTI_ACTIVITY_KIND_RUNTIME JOIN StringIds ON id = nameId
  WHERE value LIKE '%GraphLaunch%' OR value LIKE '%Synchronize%'
), last_sample AS (
  SELECT pid, max(sample) AS sample FROM api WHERE submitted GROUP BY pid
)
SELECT pid, launch, row_number() OVER (PARTITION BY pid ORDER BY start) AS ordinal,
       min(start) OVER (PARTITION BY pid) AS begin_ns,
       (SELECT min(end) FROM api b WHERE b.pid = a.pid AND b.sample = a.sample + 1 AND NOT submitted) AS end_ns
FROM api a JOIN last_sample USING (pid, sample) WHERE submitted;

-- Count kernels inside conditional bodies by time. CUPTI assigns some of
-- those launches correlation ID zero, so joining on the host ID loses them.
CREATE TEMP VIEW hosted_kernels AS
WITH bounds AS (SELECT DISTINCT pid, begin_ns, end_ns FROM hosted_submissions)
SELECT pid, correlationId AS launch, value AS entry, start,
       gridX, gridY, gridZ, blockX, blockY, blockZ, dynamicSharedMemory, registersPerThread
FROM bounds JOIN CUPTI_ACTIVITY_KIND_KERNEL ON globalPid >> 24 = pid AND start BETWEEN begin_ns AND end_ns
JOIN StringIds ON shortName = id;

-- The two robots package the same number of physics ticks differently.
-- Use the task kernel to identify MicroDuck even if a submission is missing.
CREATE TEMP VIEW hosted_runs AS
SELECT pid, max(entry = 'microduck_observe') AS walking,
       count(*) AS kernels,
       CASE WHEN max(entry IN ('Agibot089ResidentKinematics','MicroDuckBranches')) THEN 'Rumoca'
            WHEN max(entry GLOB '_kinematics_branch_*') THEN 'Warp' ELSE 'unknown' END AS arm,
       sum(entry = 'hosted_policy_adam') AS epochs
FROM hosted_kernels GROUP BY pid;

-- A subsequent AgiBot episode begins with five state arrays and new
-- exploration noise, copied between device allocations in one submission.
CREATE TEMP VIEW hosted_copies AS
WITH bounds AS (SELECT DISTINCT pid, begin_ns, end_ns FROM hosted_submissions)
SELECT pid, correlationId AS launch, count(*) AS copies,
       sum(copyKind != 8) AS off_device
FROM bounds JOIN CUPTI_ACTIVITY_KIND_MEMCPY
  ON globalPid >> 24 = pid AND start BETWEEN begin_ns AND end_ns
GROUP BY pid, correlationId;

-- A standalone servo graph identifies --reuse-physics-graphs even if the
-- trace is missing a submission. Warp's forward graph does no integration.
CREATE TEMP VIEW hosted_phases AS
WITH evidence AS (
  SELECT pid, launch, ordinal, walking, arm, count(entry) AS entries,
         sum(entry = 'MicroDuckServo') AS servo, sum(entry = 'MicroDuckGearboxRows') AS gearbox,
         sum(entry = 'microduck_observe') AS observe, sum(entry = 'microduck_target') AS target,
         sum(entry = 'hosted_policy_actor') AS actor, sum(entry = 'microduck_reward') AS reward,
         sum(entry GLOB '_kinematics_branch_*') AS kinematics,
         sum(entry GLOB '_next_time_*') AS advance,
         max(entry IN ('hosted_policy_predict', 'hosted_policy_predict_worlds')) AS learner,
         max(entry = 'sonic_policy_scatter_motor') AS scatter,
         max(entry = 'sonic_policy_gather_state') AS gather,
         max(entry = 'MicroDuckBranches') OR
           (max(entry = 'Agibot089ResidentKinematics') AND max(entry = 'sonic_newton_continue')) AS native_step,
         copies, off_device
  FROM hosted_submissions JOIN hosted_runs USING (pid) LEFT JOIN hosted_kernels USING (pid, launch)
  LEFT JOIN hosted_copies USING (pid, launch)
  GROUP BY pid, launch, ordinal
), sequence AS (
  -- Nine submissions per decision, then PPO and an inter-episode reset.
  SELECT *, ordinal % (9 * decisions + 2) AS position,
         walking AND arm = 'Warp' AND max(servo AND NOT kinematics) OVER (PARTITION BY pid) AS shared
  FROM evidence CROSS JOIN hosted_config
)
SELECT pid, launch, ordinal, shared, 9 * decisions + 2 AS stride,
  CASE WHEN learner THEN 'update'
       WHEN shared THEN CASE
         WHEN observe = 1 AND actor = 1 AND target = 1 AND servo = 1
              AND gearbox = (ordinal > 1) AND entries = 4 + gearbox THEN 'decision'
         WHEN servo = 1 AND gearbox = 1 AND entries = 2 THEN 'held'
         WHEN reward = 1 AND entries = 1 THEN 'reward'
         WHEN kinematics = 1 AND advance = 1 THEN 'physics'
         WHEN kinematics = 1 AND advance = 0 THEN 'forward'
         ELSE 'other' END
       WHEN actor THEN 'decision'
       WHEN scatter THEN 'held'
       WHEN gather THEN 'transition'
       WHEN native_step OR kinematics THEN 'physics'
       WHEN entries = 0 AND copies = 6 AND off_device = 0 THEN 'reset'
       ELSE 'other' END AS phase,
  -- Each shared decision has four servo/step pairs, a reward, then
  -- either the next forward refresh or the single final PPO graph.
  CASE WHEN shared THEN CASE
         WHEN ordinal > 60 THEN 'extra'
         WHEN ordinal = 60 THEN 'update'
         WHEN ordinal % 10 = 0 THEN 'forward'
         WHEN ordinal % 10 = 1 THEN 'decision'
         WHEN ordinal % 10 = 9 THEN 'reward'
         WHEN ordinal % 2 = 1 THEN 'held'
         ELSE 'physics' END
       WHEN walking AND ordinal = 25 THEN 'update'
       WHEN walking AND ordinal > 25 THEN 'extra'
       WHEN walking AND ordinal % 4 = 1 THEN 'decision'
       WHEN walking THEN 'physics'
       WHEN position = 9 * decisions + 1 THEN 'update'
       WHEN position = 0 THEN 'reset'
       WHEN position % 9 = 1 THEN 'decision'
       WHEN position % 9 = 0 THEN 'transition'
       WHEN position % 9 IN (3, 5, 7) THEN 'held'
       ELSE 'physics' END AS expected
FROM sequence;

SELECT arm, count(*) AS submissions,
       sum(phase != expected) + CASE
         WHEN shared THEN max(0, 60 - count(*))
         WHEN walking THEN max(0, 25 - count(*))
         ELSE (stride - 1) - count(*) % stride END AS wrong_phase,
       sum(phase = 'decision') AS decisions, sum(phase = 'held') AS held,
       sum(phase = 'physics') AS physics, sum(phase = 'transition') AS transitions,
       sum(phase = 'update') AS updates, sum(phase = 'reset') AS resets,
       epochs, kernels,
       (SELECT count(*) FROM hosted_kernels k WHERE k.pid = hosted_phases.pid
        AND k.entry = 'sonic_newton_scatter_peaks') AS calibration_probes,
       (SELECT coalesce(sum(off_device), 0) FROM hosted_copies c
        WHERE c.pid = hosted_phases.pid) AS off_device,
       sum(phase = 'forward') AS forward_graphs, sum(phase = 'reward') AS reward_graphs
FROM hosted_phases JOIN hosted_runs USING (pid) GROUP BY pid ORDER BY arm;

-- Gradient reductions may use different schedules even when both arms
-- execute the same number of Newton sweeps.
SELECT arm, entry, count(*) AS launches, gridX, blockX, registersPerThread
FROM hosted_kernels JOIN hosted_runs USING (pid)
WHERE NOT walking AND (entry GLOB '_update_gradient_grad_*'
    OR entry GLOB 'sonic_newton_initial_gradient_*'
    OR entry GLOB 'sonic_newton_stable_gradient_*')
GROUP BY pid, entry, gridX, blockX, registersPerThread
ORDER BY arm, entry;

-- Compare order and geometry across all ticks. Names and register counts
-- remain visible even where both grids and block sizes agree.
WITH ordered AS (
  SELECT phase, entry, gridX, gridY, gridZ, blockX, blockY, blockZ,
         dynamicSharedMemory, registersPerThread,
         row_number() OVER (PARTITION BY pid, launch ORDER BY start) AS slot
  FROM hosted_phases JOIN hosted_kernels USING (pid, launch)
)
SELECT phase, slot, count(*) AS instances, group_concat(DISTINCT entry) AS entries,
       count(DISTINCT printf('%d,%d,%d/%d,%d,%d/%d',gridX,gridY,gridZ,blockX,blockY,blockZ,dynamicSharedMemory)) AS shapes,
       group_concat(DISTINCT registersPerThread) AS registers
FROM ordered WHERE phase = 'update' OR (phase = 'physics' AND slot <= 21)
GROUP BY phase, slot ORDER BY phase, slot;

-- Include every conditional launch, including those with no host ID.
-- Group by actual launch shape to expose exceptional passes.
WITH observed AS (
  SELECT pid, entry, gridX, blockX, dynamicSharedMemory AS smem, registersPerThread AS regs,
    CASE WHEN entry = 'MicroDuckSmoothSolve' OR entry = 'MicroDuckDampedSolve'
              OR entry GLOB '_tile_cholesky_factorize_solve_block_*' THEN 'inertia'
         WHEN entry = 'MicroDuckHessian' OR entry GLOB '_update_gradient_JTDAJ_dense_tiled_*' THEN 'hessian'
         WHEN entry = 'MicroDuckChangeHessian' OR entry GLOB '_update_gradient_h_incremental_*' THEN 'change'
         WHEN entry = 'MicroDuckSearch' OR entry GLOB '_update_gradient_cholesky_*' THEN 'search'
         WHEN entry = 'MicroDuckLine' OR entry GLOB '_linesearch_iterative_kernel_*' THEN 'line'
         WHEN entry = 'MicroDuckDone' OR entry GLOB '_solve_done_*' THEN 'stop'
         WHEN entry = 'MicroDuckRecover' OR entry GLOB '_qfrc_constraint_from_grad_*' THEN 'recover'
    END AS stage
  FROM hosted_kernels
)
SELECT stage, arm, count(*) AS launches, gridX, blockX, smem, regs
FROM observed JOIN hosted_runs USING (pid)
WHERE walking AND stage IS NOT NULL
GROUP BY stage, arm, gridX, blockX, smem, regs
ORDER BY stage, arm;

-- Calibration for one complete update window, including conditional bodies.
-- Measure the union of this process's recorded device intervals. The remaining
-- time may include submission, waits, graph gaps and unobserved work.
WITH bounds AS (
  SELECT DISTINCT pid, begin_ns, end_ns FROM hosted_submissions WHERE end_ns > begin_ns
), activity AS (
  SELECT globalPid >> 24 AS pid, start, end FROM CUPTI_ACTIVITY_KIND_KERNEL
  UNION ALL SELECT globalPid >> 24, start, end FROM CUPTI_ACTIVITY_KIND_MEMCPY
  UNION ALL SELECT globalPid >> 24, start, end FROM CUPTI_ACTIVITY_KIND_MEMSET
), clipped AS (
  SELECT pid, max(start, begin_ns) AS lo, min(end, end_ns) AS hi
  FROM activity JOIN bounds USING (pid) WHERE start < end_ns AND end > begin_ns AND end > start
), spans AS (
  SELECT pid, lo, hi, max(hi) OVER (
    PARTITION BY pid ORDER BY lo, hi ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING
  ) AS prior_end
  FROM clipped
), totals AS (
  SELECT pid, sum(hi - lo) AS summed_ns,
         sum(max(0, hi - max(lo, coalesce(prior_end, lo)))) AS covered_ns
  FROM spans GROUP BY pid
)
SELECT arm, end_ns - begin_ns AS elapsed_ns, covered_ns, summed_ns - covered_ns AS overlap_excess_ns,
       end_ns - begin_ns - covered_ns AS uncovered_ns
FROM totals JOIN bounds USING (pid) JOIN hosted_runs USING (pid) ORDER BY arm;
