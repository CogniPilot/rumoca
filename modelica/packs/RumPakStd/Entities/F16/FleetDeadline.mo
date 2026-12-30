// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model FleetDeadline "Retain short delays on acceleration and bound catch-up after suspension"
  input Real lateMs(unit="ms") "Wall time since the previous deadline";
  input Real periodMs(unit="ms");
  input Real rate;
  input Real batching "One for asynchronous workers, zero for synchronous step replies";
  output Real delayMs(unit="ms") "Time from now to the next deadline, negative if behind";
protected
  Real allowanceMs(unit="ms");
equation
  allowanceMs=noEvent(if batching>0 and rate>1 then max(80,periodMs) else periodMs);
  delayMs=max(periodMs-lateMs,-allowanceMs);
end FleetDeadline;
