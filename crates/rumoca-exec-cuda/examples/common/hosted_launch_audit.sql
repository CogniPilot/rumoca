-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 CogniPilot Foundation.
-- Nsight Systems SQLite export, --cuda-graph-trace=node, deterministic pair only.
-- Select the last graph-bearing interval between synchronizations in each process.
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

CREATE TEMP VIEW hosted_phases AS
WITH sequence AS (
  SELECT *, ordinal % 56 AS position FROM hosted_submissions
)
SELECT pid, launch, ordinal,
  CASE WHEN max(entry IN ('hosted_policy_predict', 'hosted_policy_predict_worlds')) THEN 'update'
       WHEN max(entry = 'hosted_policy_actor') THEN 'decision'
       WHEN max(entry = 'sonic_policy_scatter_motor') THEN 'held'
       WHEN max(entry = 'sonic_policy_gather_state') THEN 'transition'
       WHEN max(entry = 'MicroDuckBranches') THEN 'physics'
       WHEN max(entry GLOB '_kinematics_branch_*') THEN 'physics'
       WHEN max(entry = 'Agibot089ResidentKinematics') AND max(entry = 'sonic_newton_continue') THEN 'physics'
       WHEN count(entry) = 0 AND copies = 6 AND off_device = 0 THEN 'reset'
       ELSE 'other' END AS phase,
  CASE WHEN walking AND ordinal = 25 THEN 'update'
       WHEN walking AND ordinal > 25 THEN 'extra'
       WHEN walking AND ordinal % 4 = 1 THEN 'decision'
       WHEN walking THEN 'physics'
       WHEN position = 55 THEN 'update'
       WHEN position = 0 THEN 'reset'
       WHEN position % 9 = 1 THEN 'decision'
       WHEN position % 9 = 0 THEN 'transition'
       WHEN position % 9 IN (3, 5, 7) THEN 'held'
       ELSE 'physics' END AS expected
FROM sequence JOIN hosted_runs USING (pid) LEFT JOIN hosted_kernels USING (pid, launch)
LEFT JOIN hosted_copies USING (pid, launch)
GROUP BY pid, launch, ordinal;

SELECT arm, count(*) AS submissions, sum(phase != expected) AS wrong_phase,
       sum(phase = 'decision') AS decisions, sum(phase = 'held') AS held,
       sum(phase = 'physics') AS physics, sum(phase = 'transition') AS transitions,
       sum(phase = 'update') AS updates, sum(phase = 'reset') AS resets,
       epochs, kernels,
       (SELECT coalesce(sum(off_device), 0) FROM hosted_copies c
        WHERE c.pid = hosted_phases.pid) AS off_device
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
