// SPDX-License-Identifier: Apache-2.0
within Rumoca.Hardware;
model Rtx3090 "Legacy grid estimator with the GeForce RTX 3090 profile"
  extends Gpu(
    multiprocessors=device.multiprocessors, warpSize=device.warpSize,
    warpsPerSm=device.warpsPerSm, blocksPerSm=device.blocksPerSm,
    fp32PerNs=device.fp32PerNs, fp64PerNs=device.fp64PerNs,
    dramBytesPerNs=device.dramBytesPerNs, cacheBytes=device.cacheBytes);
protected
  Rumoca.Compute.Hardware.Rtx3090 device;
  annotation(Documentation(info="<html>
<p>This specialization binds the grid limits to
<a href=\"modelica://Rumoca.Compute.Hardware.Rtx3090\">Rtx3090</a>. The caller still supplies
the workload, occupancy limit and calibrated time floors. Read <code>estimatedNs</code> as
predicted device time in nanoseconds.</p>
</html>"));
end Rtx3090;
