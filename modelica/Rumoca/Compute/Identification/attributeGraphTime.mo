// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
function attributeGraphTime "Attribute a graph time ratio to a pair of changed stages"
  input Real graph(min=0) "Positive duration ratio using an uninterrupted graph replay";
  input Real ratios[2] "Duration ratios measured with individual stage markers";
  input Real changed[2] "One for each stage whose deployment changed and zero otherwise";
  input Real share(min=0,max=1) "First stage fraction of profiled time at the reference deployment";
  output Real targets[2] "Log regression targets in ratio space";
protected
  Real profile;
algorithm
  // Preserve a known stage when a single change can explain the total.
  // A noisy observation can be shorter than the presumed fixed stage.
  // In that case keep both targets positive and use the profiled split.
  profile := share*ratios[1]+(1-share)*ratios[2];
  if changed[1]<=0 and changed[2]<=0 then
    targets := ones(2);
  elseif changed[1]<=0 and graph>share and share<1 then
    targets := {1.0,(graph-share)/(1-share)};
  elseif changed[2]<=0 and graph>1-share and share>0 then
    targets := {(graph-(1-share))/share,1.0};
  else
    targets := {ratios[1]*graph/profile,ratios[2]*graph/profile};
  end if;
  annotation(Documentation(info="<html>
<p>Supply positive duration ratios relative to the same reference. When only the second stage
changes, a graph ratio of 1.2 and a first-stage share of 0.5 give <code>{1,1.4}</code>. The
outputs are ratios before taking logarithms.</p>
</html>"));
end attributeGraphTime;
