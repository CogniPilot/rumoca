// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function interpolateCacheTime "Interpolate access time between observed working sets of one CPU and worker group"
  input Real bytes;
  input Real lowerBytes;
  input Real upperBytes;
  input Real lowerNs;
  input Real upperNs;
  output Real ns;
protected
  Real fraction;
algorithm
  if bytes <= lowerBytes then
    ns := lowerNs;
  elseif bytes >= upperBytes then
    ns := upperNs;
  else
    fraction := log(bytes/lowerBytes)/log(upperBytes/lowerBytes);
    ns := lowerNs*exp(fraction*log(upperNs/lowerNs));
  end if;
end interpolateCacheTime;
