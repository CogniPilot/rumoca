// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Hardware;
model Rtx3090 "NVIDIA GeForce RTX 3090, GA102, compute capability 8.6"
  // NVIDIA GA102 architecture whitepaper, Ampere tuning guide and CUDA
  // occupancy calculator. Sustained clocks and rates belong to the run.
  extends Gpu(
    multiprocessors=82, warpSize=32, schedulersPerSm=4, warpsPerSm=48,
    blocksPerSm=16, maxThreadsPerBlock=1024,
    registersPerSm=65536, registersPerThread=255, registerQuantum=256,
    sharedBytesPerSm=102400, sharedReservedBytes=1024, sharedQuantum=128,
    sectorBytes=32, cacheBytes=6291456,
    fp32PerNs=35580, fp64PerNs=556, dramBytesPerNs=936,
    fp32Slots=32, int32Slots=16, fp64SlotsPerSm=2);
end Rtx3090;
