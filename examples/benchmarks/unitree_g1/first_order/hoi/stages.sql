-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 CogniPilot Foundation.
--
-- Nsight Systems node-level export of a single headless training probe.
-- The upper word of graphNodeId identifies a graph within this capture.
-- Name graphs by their member kernels, never by their creation order.
-- Drop the first update and anything after the last complete update.
WITH kernels AS (
    SELECT k.start, k.end, s.value AS name,
           coalesce(k.graphNodeId >> 32, 0) AS graph,
           k.deviceId, k.globalPid, k.contextId, k.streamId
    FROM CUPTI_ACTIVITY_KIND_KERNEL AS k
    JOIN StringIds AS s ON s.id = k.shortName
), updates AS (
    SELECT min(end) AS first_end, max(end) AS last_end, count(*) - 1 AS n
    FROM kernels WHERE name IN ('fit_statistics', 'fit_statistics_join')
    HAVING n >= 2 AND n % 2 = 0
), samples AS (
    SELECT graph, name, end - start AS ns, n
    FROM kernels CROSS JOIN updates
    WHERE end > first_end AND end <= last_end
      AND (SELECT count(*) FROM (
          SELECT DISTINCT deviceId, globalPid, contextId, streamId
          FROM kernels
      )) = 1
), stages AS (
    SELECT CASE
        WHEN max(name = 'carry_observe') THEN 'actor forward'
        WHEN max(name = 'G1Carry_record') THEN 'physics forward and record'
        WHEN max(name = 'carry_finish') THEN 'task forward and record'
        WHEN max(name = 'carry_recompute') THEN 'actor replay and critic'
        WHEN max(name = 'carry_cost_pull') THEN 'reward pullback'
        WHEN max(name IN ('carry_seed','carry_seed_from_cost')) THEN 'task reverse'
        WHEN max(name IN ('G1Carry_saved_pullback', 'G1Carry_saved_dual')) THEN 'physics reverse'
        WHEN max(name = 'carry_control_pull') THEN 'action projection and actor reverse'
        WHEN max(name = 'fit_loss') THEN 'actor fit'
        WHEN max(name = 'fit_value') THEN 'critic fit'
        WHEN max(name IN ('fit_statistics', 'fit_statistics_join'))
            THEN 'moving average and statistics'
        WHEN max(name = 'fit_returns') THEN 'returns'
        WHEN max(name IN ('carry_begin', 'carry_begin_history', 'carry_begin_window',
                          'carry_begin_columns', 'carry_begin_joint_frame')) THEN 'sample starts'
        WHEN max(name = 'target_apply') THEN 'action targets'
        ELSE 'unknown graph ' || graph
    END AS stage, sum(ns) AS ns, max(n) AS n
    FROM samples GROUP BY graph
)
SELECT stage, n AS updates, round(ns / (n * 1e6), 4) AS ms_per_update,
       round(100.0 * ns / sum(ns) OVER (), 2) AS kernel_percent
FROM stages ORDER BY ns DESC;
