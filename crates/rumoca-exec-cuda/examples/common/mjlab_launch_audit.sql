-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 CogniPilot Foundation.
-- SONIC 089, MuJoCo Warp 4.1, Nsight Systems --cuda-graph-trace=node.
-- sqlite3 -bail -readonly -header -column -cmd '.parameter set :worlds 256' \
--   -cmd '.parameter set :updates 2' -cmd "ATTACH 'native.sqlite' AS native;" \
--   ordered.sqlite < mjlab_launch_audit.sql
-- Each arm contributes its final sample length, excluding preceding warmups
-- and any earlier comparison process. All results describe observations,
-- including differences in default (unordered) mode, without enforcing parity.
-- To replay Warp's sparse solver widths, pipe the same command through
--   awk '/^sonic089-mjw410-v1 /' > reference.profile
-- and append --mjlab-launch-profile reference.profile to the ordered native
-- command with --mjlab-check-sampling and --row-counter. The first profile
-- can also be made with the ordered database attached as both arms.
CREATE TEMP TABLE config (
  worlds INTEGER NOT NULL CHECK(worlds BETWEEN 1 AND 8192),
  ticks INTEGER NOT NULL CHECK(ticks > 0)
);
INSERT INTO config VALUES (:worlds, 24 * 4 * :updates);

-- The spelling identifies different specializations of the same Warp kernel.
CREATE TEMP TABLE stages (stage TEXT PRIMARY KEY, warp TEXT, rumoca TEXT);
INSERT INTO stages VALUES
 ('kin', '_kinematics_branch_95f8028e_cuda_kernel_forward', 'Agibot089ResidentKinematics'),
 ('contact_init', '_efc_contact_init__locals__kernel_b6522750_cuda_kernel_forward', 'SonicContactSizes'),
 ('contact_jac', '_efc_contact_jac_sparse__locals__kernel_378b312b_cuda_kernel_forward', 'SonicContactJacobian'),
 ('contact_update', '_efc_contact_update__locals__kernel_21830d71_cuda_kernel_forward', 'SonicContactRows'),
 ('setup', '_solve_init_efc_332d2fcc_cuda_kernel_forward', 'sonic_newton_initialize_solver'),
 ('initial_jac', '_mul_jac_vec_kernel__locals__kernel_620be4de_cuda_kernel_forward', 'sonic_newton_initial_jacobian'),
 ('initial_rows', '_update_constraint_efc__locals__kernel_514567f2_cuda_kernel_forward', 'sonic_newton_initial_rows'),
 ('hessian', '_JTDACJ_sparse__locals__kernel_7b18888a_cuda_kernel_forward', 'sonic_newton_hessian_groups'),
 ('hessian_delta', '_update_gradient_h_incremental_sparse__locals__kernel_42091f09_cuda_kernel_forward', 'sonic_newton_hessian_delta'),
 ('transpose', '_update_constraint_init_qfrc_constraint_blocks__locals__kernel_fbd83333_cuda_kernel_forward', 'sonic_newton_force_transpose'),
 ('ray', '_mul_jac_vec_kernel__locals__kernel_62a9a368_cuda_kernel_forward', 'sonic_newton_jacobian_ray'),
 ('rows', '_update_constraint_efc__locals__kernel_a9fb3715_cuda_kernel_forward', 'sonic_newton_update_rows'),
 ('done', '_solve_done__locals__kernel_e63b060a_cuda_kernel_forward', 'sonic_newton_check_convergence'),
 ('velocity', '_next_velocity__locals__kernel_2b617aed_cuda_kernel_forward', 'Agibot089EulerVelocity'),
 ('position', '_next_position__locals__kernel_f580ffb8_cuda_kernel_forward', 'Agibot089EulerPosition'),
 ('clock', '_next_time_64eab138_cuda_kernel_forward', 'Agibot089EulerTime');

-- Resolve each database's local symbol IDs separately. Retain memory activity
-- because native clears precede kinematics and Warp copies follow integration.
CREATE TEMP TABLE activity AS
WITH events AS (
  SELECT 'Warp' arm, start, end, globalPid, contextId, deviceId, correlationId, graphNodeId,
         shortName, gridX, gridY, gridZ, blockX, blockY, blockZ,
         dynamicSharedMemory, staticSharedMemory, registersPerThread
  FROM main.CUPTI_ACTIVITY_KIND_KERNEL
  UNION ALL
  SELECT 'Rumoca', start, end, globalPid, contextId, deviceId, correlationId, graphNodeId,
         shortName, gridX, gridY, gridZ, blockX, blockY, blockZ,
         dynamicSharedMemory, staticSharedMemory, registersPerThread
  FROM native.CUPTI_ACTIVITY_KIND_KERNEL
), names AS (
  SELECT 'Warp' arm, id shortName, stage FROM main.StringIds JOIN stages ON value = warp
  UNION ALL
  SELECT 'Rumoca', id, stage FROM native.StringIds JOIN stages ON value = rumoca
)
SELECT arm, start, end, globalPid, contextId, deviceId, correlationId, graphNodeId,
       'kernel' kind, stage, gridX, gridY, gridZ, blockX, blockY, blockZ,
       dynamicSharedMemory, staticSharedMemory, registersPerThread
FROM events LEFT JOIN names USING (arm, shortName);

INSERT INTO activity (arm, start, end, globalPid, contextId, deviceId, correlationId, graphNodeId, kind)
SELECT 'Warp', start, end, globalPid, contextId, deviceId, correlationId, graphNodeId, 'copy'
FROM main.CUPTI_ACTIVITY_KIND_MEMCPY UNION ALL
SELECT 'Warp', start, end, globalPid, contextId, deviceId, correlationId, graphNodeId, 'fill'
FROM main.CUPTI_ACTIVITY_KIND_MEMSET UNION ALL
SELECT 'Rumoca', start, end, globalPid, contextId, deviceId, correlationId, graphNodeId, 'copy'
FROM native.CUPTI_ACTIVITY_KIND_MEMCPY UNION ALL
SELECT 'Rumoca', start, end, globalPid, contextId, deviceId, correlationId, graphNodeId, 'fill'
FROM native.CUPTI_ACTIVITY_KIND_MEMSET;
CREATE INDEX activity_window ON activity(arm, globalPid, contextId, deviceId, start);

-- A nonzero correlation identifies the parent graph. Any of several independent
-- markers can identify a damaged tick even if the first kernel was lost.
CREATE TEMP TABLE bounds AS
WITH graphs AS (
  SELECT arm, globalPid, contextId, deviceId, correlationId AS launch, min(start) AS lo, max(end) AS hi
  FROM activity WHERE correlationId > 0
  GROUP BY arm, globalPid, contextId, deviceId, correlationId
  HAVING count(stage) > 0
), ranked AS (
  SELECT *, row_number() OVER (PARTITION BY arm ORDER BY lo DESC) AS rev,
         lag(lo) OVER (PARTITION BY arm ORDER BY lo DESC) AS next_lo
  FROM graphs
)
SELECT *, ticks + 1 - rev AS tick FROM ranked CROSS JOIN config WHERE rev <= ticks;

-- CUPTI gives conditional-body kernels correlation 0. Count them by interval,
-- preserving all streams. Flag overlaps or unrelated work inside the interval.
CREATE TEMP TABLE observed AS
SELECT b.tick, a.*, (coalesce(correlationId,0) NOT IN (0,b.launch)
       OR end > hi OR coalesce(graphNodeId,0) = 0) AS suspect
FROM bounds b CROSS JOIN activity a USING (arm, globalPid, contextId, deviceId)
WHERE start >= lo AND start < hi;

-- Only compare the serial landmarks of a tick. Independent streams may run
-- in either order. In particular the clock can run alongside velocity.
-- Warp's deterministic row counter has a count pass and a publication pass.
CREATE TEMP TABLE audit AS
WITH RECURSIVE cycles(n, single_pass, two_pass) AS (
  VALUES (0,'','')
  UNION ALL SELECT n+1, single_pass || ' ray rows done', two_pass || ' ray rows rows done'
  FROM cycles WHERE n < 10
), summary AS (
  SELECT arm, tick, sum(kind='kernel') kernels, sum(kind='copy') copies, sum(kind='fill') fills,
         sum(kind='kernel' AND correlationId=0) conditional_kernels, sum(suspect) suspect,
         count(*) FILTER (WHERE stage='done') AS iterations,
         count(*) FILTER (WHERE stage='rows') AS row_updates,
         count(*) FILTER (WHERE stage='clock') AS clocks,
         max(gridX) FILTER (WHERE stage='kin') AS branches,
         max(gridX) FILTER (WHERE stage='velocity') AS velocity,
         group_concat(stage,' ' ORDER BY start)
           FILTER (WHERE stage NOT IN ('clock','hessian','hessian_delta','transpose')) AS sequence
  FROM observed GROUP BY arm,tick
)
SELECT s.*, globalPid, hi > next_lo AS overlap,
       coalesce(branches=(11*worlds+255)/256 AND velocity=(61*worlds+255)/256,0) AS width_ok,
       coalesce(clocks=1 AND sequence IN (
         'kin contact_init contact_jac contact_update setup initial_jac initial_rows' || single_pass || ' velocity position',
         'kin contact_init contact_jac contact_update setup initial_jac initial_rows' || two_pass || ' velocity position'
       ),0) AS order_ok
FROM summary s JOIN bounds USING (arm,tick) LEFT JOIN cycles ON n=iterations;

WITH arms(arm) AS (VALUES ('Warp'), ('Rumoca'))
SELECT arm, worlds, ticks AS expected, count(tick) AS observed_ticks,
       count(DISTINCT globalPid) AS processes,
       ticks-count(tick) AS missing, sum(NOT order_ok) AS bad_sequence,
       sum(NOT width_ok) AS bad_width, sum(coalesce(overlap,0)) AS overlaps,
       sum(suspect) AS suspect_events, sum(iterations) AS iterations, sum(iterations=10) AS at_limit,
       sum(row_updates) AS row_updates, sum(kernels) AS kernels, sum(conditional_kernels) AS conditional_kernels,
       sum(copies) AS copies, sum(fills) AS fills
FROM arms CROSS JOIN config LEFT JOIN audit USING (arm) GROUP BY arm;

SELECT count(*) AS paired_ticks, count(*) FILTER (WHERE w.iterations<>r.iterations) AS iteration_diffs,
       min(tick) FILTER (WHERE w.iterations<>r.iterations) AS first_iteration_diff,
       count(*) FILTER (WHERE w.row_updates<>r.row_updates) AS row_launch_diffs,
       count(*) FILTER (WHERE w.kernels<>r.kernels) AS kernel_count_diffs
FROM audit w JOIN audit r USING (tick) WHERE w.arm='Warp' AND r.arm='Rumoca';

SELECT arm, tick, iterations, sequence FROM audit
WHERE NOT order_ok OR NOT width_ok OR overlap OR suspect ORDER BY tick,arm LIMIT 6;

-- Compare launch dimensions, dynamic shared memory and multiplicities per tick.
-- Static storage and register counts describe the compiled kernels reported below.
-- Report the first differing stage even when totals happen to cancel.
WITH shapes AS (
  SELECT tick, stage, gridX, gridY, gridZ, blockX, blockY, blockZ, dynamicSharedMemory,
         sum(arm='Warp') AS stock, sum(arm='Rumoca') AS native
  FROM observed WHERE stage IS NOT NULL
  GROUP BY tick, stage, gridX, gridY, gridZ, blockX, blockY, blockZ, dynamicSharedMemory
), mismatches AS (
  SELECT tick, stage, max(stock=0 OR native=0) AS dimension_diff
  FROM shapes WHERE stock<>native GROUP BY tick,stage
)
SELECT stage, count(*) AS differing_ticks, min(tick) AS first_tick, sum(dimension_diff) AS shape_or_dynamic_diffs
FROM mismatches GROUP BY stage ORDER BY first_tick,stage;

SELECT stage, arm, count(*) AS launches, count(DISTINCT tick) AS ticks,
       printf('%dx%dx%d',gridX,gridY,gridZ) AS grid, printf('%dx%dx%d',blockX,blockY,blockZ) AS block,
       registersPerThread AS regs, staticSharedMemory AS static_B, dynamicSharedMemory AS dynamic_B
FROM observed JOIN stages USING (stage)
GROUP BY stages.rowid,arm,gridX,gridY,gridZ,blockX,blockY,blockZ,regs,static_B,dynamic_B
ORDER BY stages.rowid,arm;

-- Emit one replayable line only for a complete two-pass reference with
-- invariant shapes and one transpose per initial or incremental Hessian.
-- Preserve rounded grid sizes so small batches keep the last partial CTA.
WITH reference AS (
  SELECT t.tick, t.iterations, o.stage, o.gridX, o.blockX, c.worlds, c.ticks,
         o.gridY=1 AND o.gridZ=1 AND o.blockY=1 AND o.blockZ=1
         AND o.dynamicSharedMemory=CASE o.stage WHEN 'transpose' THEN 16*o.blockX ELSE 0 END
         AND CASE o.stage WHEN 'transpose' THEN o.gridX=c.worlds AND o.blockX%32=0
                          WHEN 'hessian' THEN o.blockX=128 ELSE o.blockX=256 END AS shape_ok
  FROM observed o JOIN audit t USING (arm,tick) CROSS JOIN config c
  WHERE o.arm='Warp' AND t.order_ok AND t.width_ok AND NOT coalesce(t.overlap,0)
    AND NOT t.suspect AND t.row_updates=2*t.iterations
    AND o.stage IN ('initial_rows','contact_init','hessian','hessian_delta','transpose')
), checked AS (
  SELECT tick, worlds, ticks,
         max(gridX) FILTER (WHERE stage='initial_rows') AS row_grid,
         max(gridX) FILTER (WHERE stage='contact_init') AS contact_grid,
         max(gridX) FILTER (WHERE stage='hessian') AS initial_grid,
         max(gridX) FILTER (WHERE stage='hessian_delta') AS delta_grid,
         max(blockX) FILTER (WHERE stage='transpose') AS transpose_threads
  FROM reference GROUP BY tick,worlds,ticks,iterations
  HAVING min(shape_ok)=1 AND count(*) FILTER (WHERE stage='initial_rows')=1
     AND count(*) FILTER (WHERE stage='contact_init')=1
     AND count(*) FILTER (WHERE stage='hessian')=1
     AND count(*) FILTER (WHERE stage='hessian_delta')=iterations
     AND count(*) FILTER (WHERE stage='transpose')=1+iterations
     AND count(DISTINCT gridX) FILTER (WHERE stage='hessian_delta')<=1
     AND count(DISTINCT blockX) FILTER (WHERE stage='transpose')=1
)
SELECT printf('sonic089-mjw410-v1 %d %d %d %d %d %d %d',worlds,:updates,min(row_grid),
              min(contact_grid),min(initial_grid),min(delta_grid),min(transpose_threads)) AS launch_profile
FROM checked GROUP BY worlds,ticks
HAVING count(*)=ticks AND (SELECT count(DISTINCT globalPid) FROM audit WHERE arm='Warp')=1
   AND min(row_grid)=max(row_grid) AND min(contact_grid)=max(contact_grid)
   AND min(initial_grid)=max(initial_grid) AND min(delta_grid)=max(delta_grid)
   AND min(transpose_threads)=max(transpose_threads);
