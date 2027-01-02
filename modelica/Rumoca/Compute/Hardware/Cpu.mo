// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Hardware;
partial model Cpu "Cache domains and execution resources of a homogeneous group of cores"
  parameter Integer physicalCores(min=1);
  parameter Integer threadsPerCore(min=1);
  parameter Integer vectorBits(min=1) "Largest vector width used by the deployment";
  parameter Integer lineBytes(min=1);
  parameter Integer l1DataBytes(min=1) "Per physical core";
  parameter Integer l2Bytes(min=1) "Per physical core";
  parameter Integer l3Bytes(min=1) "Capacity of a single shared last-level domain";
  parameter Integer l3Domains(min=1) "Use placement to determine which workers share a domain";
  annotation(Documentation(info="<html>
<p>Describe one homogeneous set of physical cores. Vector width uses bits and cache capacities
use bytes. L1 data and L2 sizes are per core. The L3 size covers a single sharing domain, so
use worker placement to decide which threads compete for it.</p>
</html>"));
end Cpu;
