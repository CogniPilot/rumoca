// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeMapFeatures "Time for a contiguous independent map with a chain of dependent updates"
  input Real points;
  input Real depth;
  input Real cacheBytes;
  input Real workers;
  input Real device;
  output Real analytic[32];
  output Real shape[12];
  output Real baseNs;
protected
  Real logN, logD, work, bytes, spill, fraction, issue, launch, waves;
algorithm
  analytic := zeros(32);
  analytic[1] := 1;
  // The two streams contain one FP64 value each. A device launch
  // includes submission and completion even for the smallest map.
  bytes := 16*points;
  work := points*depth;
  logN := log(points)/14;
  logD := log(depth)/5;
  spill := max(0,1-cacheBytes/bytes);
  fraction := bytes/(bytes+cacheBytes);
  waves := points/max(1,workers);
  launch := if device > 0 then 4000 else 20;
  issue := if device > 0 then max(1,waves)*depth else work/workers;
  baseNs := launch + issue;
  analytic[2] := logN;
  analytic[3] := logD;
  analytic[4] := logN*logD;
  analytic[5] := logN*logN;
  analytic[6] := logD*logD;
  analytic[7] := spill;
  analytic[8] := fraction;
  analytic[9] := issue/baseNs;
  analytic[10] := analytic[9]*logD;
  analytic[11] := analytic[9]*logN;
  analytic[12] := fraction*logD;
  analytic[13] := spill*logD;
  analytic[14] := 1/depth;
  analytic[15] := max(0,1-waves);
  analytic[16] := min(1,waves);
  analytic[17] := log(1+waves);
  analytic[18] := analytic[17]*logD;
  analytic[19] := log(1+work/100000);
  analytic[20] := log(1+work/1000000);
  analytic[21] := log(1+points/1000);
  analytic[22] := log(1+points/10000);
  analytic[23] := analytic[9]*analytic[14];
  analytic[24] := analytic[9]*fraction;
  shape := {logN, logD, logN*logD, spill, fraction, analytic[9], analytic[10],
    analytic[14], analytic[16], analytic[17]/8, analytic[19]/6, analytic[21]/8};
end encodeMapFeatures;
