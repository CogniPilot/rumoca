// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
function guardLaunchCost "Rank a profiled launch separately from an estimated one"
  input Real ratio "Predicted service time relative to the current schedule";
  input Real logError "Transfer error when calibrating on other widths";
  input Real radius "Feature leverage of this width";
  input Real reference[3] "Early, middle and late median times or all zeros";
  input Real observed[3] "Medians at a measured curve knot or all zeros";
  output Real cost;
  output Real worstWindow "Maximum observed window ratio, zero if not measured";
algorithm
  // Estimating an unseen partition and replaying an observed one have
  // different uncertainties. Guard a measured knot against timing drift.
  worstWindow := 0;
  if min(reference) > 0 and min(observed) > 0 then
    for w in 1:3 loop
      worstWindow := max(worstWindow,observed[w]/reference[w]);
    end for;
    cost := max(ratio,worstWindow);
  else
    cost := ratio*exp(logError*(1+radius));
  end if;
end guardLaunchCost;
