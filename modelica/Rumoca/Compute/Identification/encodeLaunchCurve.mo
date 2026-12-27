// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


within Rumoca.Compute.Identification;
function encodeLaunchCurve "Interpolate measured residuals around a launch cost prediction"
  input Real lower[5] "Width, observed time, constant, issue and fitted issue estimates";
  input Real upper[5] "Same fields on the upper bracket";
  input Real query[4] "Width and the three priors at the requested launch";
  output Real prediction[3];
protected
  Real fraction, left, right;
algorithm
  // Clamp residuals at an endpoint. The hardware prior can still change
  // with a new occupancy limit, SM wave or partial-warp issue round.
  if query[1] <= lower[1] then
    fraction := 0;
  elseif query[1] >= upper[1] then
    fraction := 1;
  else
    fraction := log(query[1]/lower[1])/log(upper[1]/lower[1]);
  end if;
  for i in 1:3 loop
    left := log(lower[2]/lower[i+2]);
    right := log(upper[2]/upper[i+2]);
    prediction[i] := query[i+1]*exp((1-fraction)*left+fraction*right);
  end for;
end encodeLaunchCurve;
