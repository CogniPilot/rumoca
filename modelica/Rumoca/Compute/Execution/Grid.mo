// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Execution;
model Grid "Estimated time of one grid of independent thread blocks"
  parameter Real multiprocessors(min=1);
  parameter Real warpSize(min=1);
  parameter Real warpsPerSm(min=1);
  parameter Real blocksPerSm(min=1);
  parameter Real fp32PerNs(min=0) "Operations per ns for the whole device";
  parameter Real fp64PerNs(min=0);
  parameter Real dramBytesPerNs(min=0);
  parameter Real cacheBytes(min=1) "Effective shared L2 capacity";
  input Real blocks "Grid size including a partially filled final block";
  input Real threads "Threads per block";
  input Real residentLimit "Compiled occupancy limit including registers and shared memory";
  input Real iterations "Serial passes per lane";
  input Real fp32 "Operations per lane and pass";
  input Real fp64 "Operations per lane and pass";
  input Real dramBytes "Expected DRAM traffic per lane and pass after caching";
  input Real wavePassNs "Calibrated time floor for one dependent pass of a resident wave";
  input Real footprintBytes "Unique bytes reused across this launch";
  input Real streamingPassNs "Time floor when the working set exceeds cache capacity";
  input Real dispatchNs "Fixed device cost of this node in its deployment";
  output Real resident "Blocks per multiprocessor";
  output Real waves;
  output Real computeNs;
  output Real memoryNs;
  output Real dependencyNs;
  output Real estimatedNs "Device time, excluding host enqueue and synchronization";
protected
  Real warps;
  Real active;
  Real lanes;
  Real streamingFraction;
equation
  warps = noEvent(ceil(threads / warpSize));
  resident = min(residentLimit, min(blocksPerSm, noEvent(floor(warpsPerSm / warps))));
  waves = noEvent(ceil(blocks / resident / multiprocessors));
  active = min(multiprocessors, blocks);
  lanes = blocks * threads * iterations;
  computeNs = lanes * multiprocessors / active * (fp32 / fp32PerNs + fp64 / fp64PerNs);
  memoryNs = lanes * dramBytes / dramBytesPerNs;
  // First-order transition from one to two cache capacities.
  streamingFraction = min(1.0, max(0.0, footprintBytes / cacheBytes - 1.0));
  dependencyNs = waves * iterations *
    (wavePassNs + streamingFraction * (streamingPassNs - wavePassNs));
  estimatedNs = dispatchNs + max(dependencyNs, max(computeNs, memoryNs));
  annotation(Documentation(info="<html>
<p>Supply positive block and thread counts, nonzero throughput rates and enough resources for
at least one resident block. <code>estimatedNs</code> adds dispatch time to the largest of the
compute, memory and dependency estimates. Host enqueue and synchronization are outside this
estimate.</p>
</html>"));
end Grid;
