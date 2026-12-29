// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function workloadBasis "Calibrate one device, implementation and workload over a measured range"
  input Real count "Work units, for example rendered pixels at a fixed quality";
  input Real smallCount, largeCount "Smallest and largest measured training sizes";
  input Real smallNs, largeNs "Median completed durations at the two sizes";
  input Real projection[31,13] "Fixed hidden layer from initialize";
  output Real analytic[32];
  output Real hidden[32];
  output Real baseNs;
protected
  Real setup, rate, work, fraction, ratio, position, logPosition;
  Real shape[12];
algorithm
  // Fit an intercept and per-item cost without assuming a processor type,
  // cache size, workgroup width or any particular unit of work.
  if largeNs > smallNs then
    (setup, rate) := fitTransferLink(smallCount, largeCount, smallNs, largeNs);
    work := count/rate;
  else
    setup := smallNs;
    work := 0;
  end if;
  fraction := work/max(1, setup + work);
  ratio := count/largeCount;
  position := (count-smallCount)/(largeCount-smallCount);
  logPosition := log(count/smallCount)/log(largeCount/smallCount);
  shape := {ratio, fraction, position, logPosition, sqrt(ratio), smallCount/count,
    1-fraction, ratio*ratio, logPosition*logPosition, position*fraction,
    position*(1-position), ratio*logPosition};
  (analytic, hidden, baseNs) := basis(shape, work, 0, 0, setup, projection);
end workloadBasis;
