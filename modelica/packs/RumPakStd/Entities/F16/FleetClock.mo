// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model FleetClock "Sample steering and damage on committed formation ticks"
  input Real reduced "One when every pilot uses the reduced plant";
  input Real remaining "Ticks left before the next reference sample";
  input Real rate "Requested simulation seconds per wall second";
  input Real batching "One if the transport can dispatch multiple ticks together";
  output Real stepSize(unit="s") "Each pilot and the arena advance by this interval";
  output Real sampleInputs, count, nextRemaining;
  output Real budgetMs(unit="ms") "Per-tick wall time";
  output Real periodMs(unit="ms") "Wall time for the dispatched packet";
protected
  Real available,limit;
equation
  stepSize=0.04;
  sampleInputs=noEvent(if remaining<=0 then 1 else 0);
  available=noEvent(if remaining>0 then remaining else if reduced>0 and batching>0 then 4 else 1);
  limit=noEvent(if batching>0 then max(1,floor(rate/4)) else 1);
  count=min(available,limit);
  nextRemaining=available-count;
  budgetMs=1000*stepSize/max(1e-9,rate);
  periodMs=count*budgetMs;
end FleetClock;
