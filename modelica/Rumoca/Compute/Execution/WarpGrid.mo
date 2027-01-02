// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Execution;
partial model WarpGrid "Uniform independent groups with strided work and a finite grid"
  replaceable model Device = Rumoca.Compute.Hardware.Gpu;
  Device gpu;
  input Real groups "Independent instances, at least one";
  input Real lanes "Threads per instance, dividing or a multiple of a warp";
  input Real groupsPerBlock "Whole groups per block";
  input Real points "Work items per instance, at least one";
  input Real registers "Registers per thread reported by the compiler";
  input Real sharedBytes "Static plus dynamic shared bytes per block";
  input Real residentLimit "Additional limit from the driver, or device block limit";
  input Real clockGHz "Measured SM clock, cycles per ns";
  input Real fp32 "FP32 warp instructions per iteration, counting an FMA once";
  input Real int32 "INT32 instructions sharing an FP32 pipeline";
  input Real fp64 "FP64 instructions";
  input Real other "Additional issued instructions including addressing and branches";
  input Real dependencyCycles "Longest chain per iteration including exposed latency";
  input Real barriers "Synchronizations on one group's critical path";
  input Real barrierCycles "Exposed cycles per synchronization";
  input Real globalSectors "Coalesced sectors per instance including all iterations";
  input Real missFraction "Fraction of sector bytes reaching device memory";
  input Real sustainedFraction "Fraction of peak DRAM bandwidth";
  input Real dispatchNs "Measured launch overhead within the deployment";
  output Real blocks;
  output Real threads;
  output Real warpsPerBlock;
  output Real registerLimit;
  output Real sharedLimit;
  output Real resident "Zero if the requested launch cannot be scheduled";
  output Real waves;
  output Real passes;
  output Real warpIterations "Dynamic warp iterations, including partially active warps";
  output Real utilization "Useful lane iterations divided by issued lane slots";
  output Real issueNs;
  output Real memoryNs;
  output Real dependencyNs;
  output Real estimatedNs "Invalid geometries return -1";
protected
  Real warp;
  Real partitions;
  Real perWarp;
  Real perBlock;
  Real lastGroups;
  Real tailPoints;
  Real fullWork;
  Real lastWork;
  Real waveCapacity;
  Real fullWaves;
  Real tailBlocks;
  Real criticalBlocks;
  Real busiestWarps;
  Real lastWarps;
  Real fullRounds;
  Real tailRounds;
  Real finalPass;
  Real finalBlocks;
  Real shortBlock;
  Real cyclesPerIssue;
  Real perWave;
  Real tail;
  Real passNs;
  Real bytesNs;
  Real fullTime;
  Real tailTime;
equation
  warp = gpu.warpSize;
  partitions = gpu.schedulersPerSm;
  threads = lanes*groupsPerBlock;
  blocks = noEvent(ceil(groups/max(1,groupsPerBlock)));
  warpsPerBlock = noEvent(ceil(threads/warp));
  perWarp = gpu.registerQuantum*noEvent(ceil(registers*warp/gpu.registerQuantum));
  perBlock = gpu.sharedQuantum*noEvent(ceil((sharedBytes+gpu.sharedReservedBytes)/gpu.sharedQuantum));
  registerLimit = noEvent(floor(partitions*floor(gpu.registersPerSm/partitions/max(1,perWarp))/max(1,warpsPerBlock)));
  sharedLimit = noEvent(floor(gpu.sharedBytesPerSm/max(1,perBlock)));
  resident = if noEvent(lanes<1 or groups<1 or groupsPerBlock<1 or points<1 or
      floor(lanes)<lanes or floor(groups)<groups or floor(groupsPerBlock)<groupsPerBlock or
      floor(points)<points or floor(max(warp,lanes)/max(1,min(warp,lanes)))*min(warp,lanes)<max(warp,lanes) or
      threads>gpu.maxThreadsPerBlock or registers>gpu.registersPerThread or
      registers<0 or sharedBytes<0 or clockGHz<=0 or sustainedFraction<=0 or
      sustainedFraction>1 or missFraction<0 or missFraction>1)
    then 0 else max(0,min(min(registerLimit,sharedLimit),min(gpu.blocksPerSm,
      min(noEvent(floor(residentLimit)),noEvent(floor(gpu.warpsPerSm/max(1,warpsPerBlock)))))));

  // Inactive lanes still occupy an instruction slot. If groups share a
  // warp, the last incomplete group never creates a new, separate warp.
  passes = noEvent(ceil(points/max(1,lanes)));
  tailPoints = points-(passes-1)*lanes;
  lastGroups = groups-(blocks-1)*groupsPerBlock;
  fullWork = (passes-1)*warpsPerBlock +
    (if noEvent(lanes<=warp) then warpsPerBlock else groupsPerBlock*noEvent(ceil(tailPoints/warp)));
  lastWork = (passes-1)*noEvent(ceil(lastGroups*lanes/warp)) +
    (if noEvent(lanes<=warp) then noEvent(ceil(lastGroups*lanes/warp))
     else lastGroups*noEvent(ceil(tailPoints/warp)));
  warpIterations = (blocks-1)*fullWork+lastWork;
  utilization = groups*points/max(1,warpIterations*warp);

  // A partial final wave needs its own service time. Under balanced
  // placement the last block can shorten the critical SM only when it
  // is the sole SM to receive that many blocks.
  waveCapacity = max(1,resident*gpu.multiprocessors);
  fullWaves = noEvent(floor((blocks-1)/waveCapacity));
  waves = fullWaves+1;
  tailBlocks = blocks-fullWaves*waveCapacity;
  criticalBlocks = noEvent(ceil(tailBlocks/gpu.multiprocessors));
  busiestWarps = resident*fullWork;
  lastWarps = (criticalBlocks-1)*fullWork +
    (if noEvent(tailBlocks<=(criticalBlocks-1)*gpu.multiprocessors+1) then lastWork else fullWork);

  // The integer pipeline shares part of the floating-point capacity.
  // A warp cannot issue faster than the scheduler or the busiest pipe.
  cyclesPerIssue = max(fp32+int32+fp64+other,
    max(warp*(fp32+int32)/gpu.fp32Slots,warp*int32/gpu.int32Slots));
  finalPass = fullWork-(passes-1)*warpsPerBlock;
  shortBlock = if noEvent(tailBlocks<=(criticalBlocks-1)*gpu.multiprocessors+1) then 1 else 0;
  finalBlocks = (criticalBlocks-shortBlock)*warpsPerBlock+shortBlock*noEvent(ceil(lastGroups*lanes/warp));
  fullRounds = (passes-1)*noEvent(ceil(resident*warpsPerBlock/partitions)) +
    noEvent(ceil(resident*finalPass/partitions));
  tailRounds = (passes-1)*noEvent(ceil(finalBlocks/partitions)) +
    noEvent(ceil((lastWarps-(passes-1)*finalBlocks)/partitions));
  perWave = max(fullRounds*cyclesPerIssue,
    busiestWarps*warp*fp64/gpu.fp64SlotsPerSm)/max(1e-12,clockGHz);
  tail = max(tailRounds*cyclesPerIssue,
    lastWarps*warp*fp64/gpu.fp64SlotsPerSm)/max(1e-12,clockGHz);
  issueNs = fullWaves*perWave+tail;
  passNs = (passes*dependencyCycles+barriers*barrierCycles)/max(1e-12,clockGHz);
  dependencyNs = waves*passNs;
  bytesNs = globalSectors*gpu.sectorBytes*missFraction/max(1e-12,sustainedFraction*gpu.dramBytesPerNs);
  memoryNs = groups*bytesNs;
  fullTime = max(max(passNs,perWave),waveCapacity*groupsPerBlock*bytesNs);
  tailTime = max(max(passNs,tail),(groups-fullWaves*waveCapacity*groupsPerBlock)*bytesNs);
  estimatedNs = if noEvent(resident>0) then dispatchNs+fullWaves*fullTime+tailTime else -1;
  annotation(Documentation(info="<html>
<p>Bind Device to a concrete profile. Supply compiler register counts, shared bytes per block
and a measured clock in GHz. Inspect <code>resident</code> before comparing times. Zero
resident blocks indicate an unschedulable request and an estimate of −1 signals invalid
geometry.</p>
</html>"));
end WarpGrid;
