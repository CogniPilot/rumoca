// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model ContinuationTests "Continuation near an initially unreachable endpoint"
  import C = Rumoca.DifferentialEquations.Continuation;
  constant Real resolution = 1/16384;
  Real first, minimum;
  Integer attempts;
  Real reduced;
  Boolean exhausted;
  Real candidate, last;
  Boolean finished, tooClose;
equation
  (first,minimum,attempts) = C.limits();
  (reduced,exhausted) = C.retry(resolution,resolution);
  (candidate,finished) = C.interiorStart(0.5,1,resolution);
  (last,tooClose) = C.interiorStart(1-resolution,1,resolution);
  assert(first > minimum and attempts > 0, "The first trial is affordable");
  assert(C.propose(0.95,first) == 1, "Clip to the actual equations");
  assert(C.advance(0.5,0.5,false,minimum) == 0.5 and C.advance(0.5,0.5,true,minimum) == 0.375,
    "An earlier failure reserves room for an interior solve");
  assert(C.advance(1-2*minimum,first,true,minimum) == minimum and
    C.advance(1-minimum,first,true,minimum) == minimum, "Finish at the resolution limit");
  assert(exhausted and reduced == minimum/2, "Reject a trial below resolution");
  assert(candidate == 0.75 and not finished, "Search inside the remaining interval");
  assert(tooClose and last < 1, "Stop when no interior step fits at the chosen resolution");
end ContinuationTests;
