// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Hardware;
partial model Gpu "SIMT resource limits per device, SM and scheduler"
  parameter Real multiprocessors(min=1);
  parameter Real warpSize(min=1);
  parameter Real schedulersPerSm(min=1) "Independent register partitions";
  parameter Real warpsPerSm(min=1);
  parameter Real blocksPerSm(min=1);
  parameter Real maxThreadsPerBlock(min=1);
  parameter Real registersPerSm(min=1) "32-bit registers";
  parameter Real registersPerThread(min=1);
  parameter Real registerQuantum(min=1) "Allocation unit per warp in registers";
  parameter Real sharedBytesPerSm(min=1) "After the shared memory carveout";
  parameter Real sharedReservedBytes(min=0) "Per resident block";
  parameter Real sharedQuantum(min=1) "Allocation unit per block in bytes";
  parameter Real sectorBytes(min=1);
  parameter Real cacheBytes(min=1) "Shared L2 capacity";
  parameter Real fp32PerNs(min=0) "Peak FP32 operations per ns including fused multiply-adds";
  parameter Real fp64PerNs(min=0) "Peak FP64 operations per ns including fused multiply-adds";
  parameter Real dramBytesPerNs(min=0) "Theoretical memory bandwidth";
  parameter Real fp32Slots(min=1) "FP32 instructions per scheduler cycle across all lanes";
  parameter Real int32Slots(min=1) "FP32 slots per scheduler also able to issue INT32";
  parameter Real fp64SlotsPerSm(min=1) "FP64 instructions per SM cycle across all lanes";
  annotation(Documentation(info="<html>
<p>Keep limits at their declared scope. Registers count 32-bit slots per multiprocessor,
shared storage uses bytes and operation rates apply to the whole device. Extend this partial
model with a concrete profile before using it in a timing estimate.</p>
</html>"));
end Gpu;
