// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Hardware;
model Ryzen5950X "AMD Ryzen 9 5950X, Zen 3"
  extends Cpu(physicalCores=16, threadsPerCore=2, vectorBits=256, lineBytes=64,
    l1DataBytes=32768, l2Bytes=524288, l3Bytes=33554432, l3Domains=2);
  annotation(Documentation(info="<html>
<p><a href=\"https://www.amd.com/en/products/processors/desktops/ryzen/5000-series/amd-ryzen-9-5950x.html\">AMD Ryzen 9 5950X</a>.
The cache sizes, line length and sharing groups were checked with Linux CPU cache sysfs.
A core sees one 32 MiB L3. The running clock, memory timings and other
users of that cache affect measured access time.</p>
</html>"));
end Ryzen5950X;
