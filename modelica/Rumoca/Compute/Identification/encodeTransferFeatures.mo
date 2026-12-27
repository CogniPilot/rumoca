// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeTransferFeatures "Duration of one synchronized transfer with a fixed direction and host allocation policy"
  input Real bytes;
  input Real setupNs;
  input Real bytesPerNs;
  input Real cacheBytes;
  output Real analytic[32];
  output Real shape[12];
  output Real baseNs;
protected
  Real payload, fraction, position, pressure;
algorithm
  analytic := zeros(32);
  analytic[1] := 1;
  payload := bytes/bytesPerNs;
  baseNs := setupNs + payload;
  fraction := payload/baseNs;
  position := log(1+bytes)/16;
  pressure := bytes/(bytes+cacheBytes);
  analytic[2] := fraction;
  analytic[3] := position;
  analytic[4] := fraction*position;
  analytic[5] := fraction*fraction;
  analytic[6] := pressure;
  analytic[7] := max(0,1-cacheBytes/bytes);
  analytic[8] := min(1,bytes/4096);
  analytic[9] := min(1,bytes/65536);
  analytic[10] := min(1,bytes/1048576);
  shape := {fraction,position,analytic[4],analytic[5],pressure,analytic[7],
    analytic[8],analytic[9],analytic[10],0.0,0.0,0.0};
end encodeTransferFeatures;
