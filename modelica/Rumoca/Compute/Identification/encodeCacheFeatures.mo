// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeCacheFeatures "Nanoseconds per access for repeated walks of a private buffer"
  input Real bytes;
  input Real l1Bytes;
  input Real l2Bytes;
  input Real l3Bytes;
  input Real domainWorkers;
  input Real totalWorkers;
  input Real lineBytes;
  output Real analytic[32];
  output Real shape[12];
  output Real baseNs;
protected
  Real r[3], miss[3], pressure[3], near[3];
  Real pages, shared, busy, footprint;
algorithm
  analytic := zeros(32);
  analytic[1] := 1;
  // A capacity ratio is local to a cache. Peers in other last-level
  // domains can compete for memory bandwidth without using this L3.
  r := {bytes/l1Bytes, bytes/l2Bytes, bytes*domainWorkers/l3Bytes};
  shared := log(domainWorkers);
  busy := log(totalWorkers);
  footprint := log(max(1,bytes/lineBytes))/12;
  pages := log(max(1,bytes/4096))/10;
  for i in 1:3 loop
    miss[i] := max(0,1-1/r[i]);
    pressure[i] := r[i]*r[i]/(1+r[i]*r[i]);
    near[i] := min(r[i],1/r[i]);
    analytic[1+i] := miss[i];
    analytic[4+i] := pressure[i];
    analytic[7+i] := near[i];
    analytic[10+i] := max(0,log(r[i]));
    analytic[13+i] := shared*pressure[i];
    analytic[16+i] := busy*pressure[i];
  end for;
  analytic[20] := pages;
  analytic[21] := footprint;
  analytic[22] := shared;
  analytic[23] := busy;
  analytic[24] := max(0,1-262144/bytes);
  analytic[25] := max(0,1-8388608/bytes);
  analytic[26] := busy*miss[3];
  analytic[27] := shared*miss[3];
  analytic[28] := min(1,bytes/l3Bytes);
  analytic[29] := max(0,1-l3Bytes/bytes);
  shape := {footprint, pages, shared/2, busy/2, pressure[1], pressure[2],
    pressure[3], miss[1], miss[2], miss[3], near[3], analytic[28]};
  baseNs := 1;
end encodeCacheFeatures;
