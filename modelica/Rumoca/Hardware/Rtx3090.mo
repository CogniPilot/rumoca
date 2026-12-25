// SPDX-License-Identifier: Apache-2.0
within Rumoca.Hardware;
model Rtx3090 "GA102 reference ceilings, overridable with measured sustained rates"
  // NVIDIA Ampere GA102 whitepaper, Appendix A, and Ampere tuning guide.
  extends Gpu(
    multiprocessors=82, warpSize=32, warpsPerSm=48, blocksPerSm=16,
    fp32PerNs=35580, fp64PerNs=556, dramBytesPerNs=936, cacheBytes=6291456);
end Rtx3090;
