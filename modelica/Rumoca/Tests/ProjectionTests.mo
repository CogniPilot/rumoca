// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model ProjectionTests "Limits and conditioning boundaries for algebraic projection"
  import P = Rumoca.DifferentialEquations.Projection;
  extends P.Defaults;
  Real regular, boundary;
  Boolean retained, folded, keepBoundary, foldedBoundary;
  Real keep = P.keepThreshold(1,projection.keepFraction);
equation
  (regular,folded,retained) = P.assessChart(0.125,0.25,0.125,1);
  (boundary,foldedBoundary,keepBoundary) = P.assessChart(0.25,0.25,0.25,1);
  assert(regular == 0.25 and folded and not retained, "A fold takes precedence");
  assert(boundary == 0.25 and not foldedBoundary and keepBoundary, "Include the regular boundary");
  assert(keep == 0.5 and not P.preferChart(0.25,0.375,0,1,projection.improvement,false,0),
    "Require a strict conditioning improvement");
  assert(P.preferChart(0.25,0.5,0.5,1,projection.improvement,true,0.375) and
    not P.preferChart(0.25,0.5,0.5,1,projection.improvement,true,0.5) and
    not P.preferChart(0.25,0.5,0.625,1,projection.improvement,false,0),
    "Select the first best regular chart");
  assert(projection.tolerance > 0 and projection.trustFraction*projection.trustIterations >= 1
    and projection.sufficientDecrease > 0 and projection.sufficientDecrease < 1
    and projection.correctionFloor > 0 and projection.correctionFloor < 1,
    "A bounded step can make progress within the sweep budget");
end ProjectionTests;
