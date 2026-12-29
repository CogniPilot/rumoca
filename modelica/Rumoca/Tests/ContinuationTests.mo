// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model ContinuationTests "Continuation near an initially unreachable endpoint"
  import C = Rumoca.DifferentialEquations.Continuation;
  Real first, minimum;
  Integer attempts;
  Real reduced;
  Boolean exhausted;
equation
  (first,minimum,attempts) = C.limits();
  (reduced,exhausted) = C.retry(0.00006103515625,0.00006103515625);
  assert(first > minimum and attempts > 0, "The first trial is affordable");
  assert(C.propose(0.95,first) == 1, "Clip to the actual equations");
  assert(C.advance(0.5,0.5,false,minimum) == 0.5 and C.advance(0.5,0.5,true,minimum) == 0.375,
    "An earlier failure reserves room for an interior solve");
  assert(C.advance(1-2*minimum,first,true,minimum) == minimum and
    C.advance(1-minimum,first,true,minimum) == minimum, "Finish at the resolution limit");
  assert(exhausted and reduced == minimum/2, "Reject a trial below resolution");
end ContinuationTests;
