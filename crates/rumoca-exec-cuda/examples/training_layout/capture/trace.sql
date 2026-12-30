PRAGMA query_only = ON;
-- Keep the two actor graphs from fully observed updates after warm-up.
-- The same query also captures launch switches so renamed traces are rejected.
SELECT 'arg', value FROM META_DATA_CAPTURE
WHERE name GLOB 'PROCESS_0:ARGUMENT_[0-9]*'
ORDER BY CAST(substr(name, length('PROCESS_0:ARGUMENT_')+1) AS INTEGER);
WITH kernels AS (
 SELECT g.uuid device, k.globalPid pid,k.contextId context,k.streamId stream,
   k.graphNodeId >> 32 graph,k.graphNodeId & 4294967295 node,
   k.start started,k.end finished,k.gridX rows,k.blockX threads,s.value name
 FROM CUPTI_ACTIVITY_KIND_KERNEL k JOIN StringIds s ON s.id=k.shortName
 JOIN TARGET_INFO_GPU g ON g.id=k.deviceId
), timed AS (
 SELECT min(finished) first,max(finished) last,count(*) - 1 updates
 FROM kernels WHERE name IN ('fit_statistics','fit_statistics_join')
 HAVING updates>=2 AND updates%2=0
), live AS (
 SELECT * FROM kernels CROSS JOIN timed
 WHERE finished>first AND finished<=last
 AND NOT EXISTS (SELECT 1 FROM kernels WHERE finished<=started)
 AND (SELECT count(*) FROM (SELECT DISTINCT device,pid,context,stream FROM kernels))=1
), roles AS (
 SELECT graph, CASE WHEN max(name='carry_inputs') THEN 'forward'
                    WHEN max(name='carry_recompute') THEN 'reverse' END role
 FROM live GROUP BY graph
)
SELECT device,role,graph,node,name,rows,threads,updates,count(*) calls,
       sum(finished-started) elapsed_ns
FROM live JOIN roles USING (graph) WHERE role IS NOT NULL
GROUP BY device,role,graph,node,name,rows,threads,updates
ORDER BY role,min(started);
