// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
model FleetBatches "Equipment mesh instance budgets for a formation"
  input Real aircraft "Number of seats in this match";
  output Real AIM9X, Cannon, Pylon, CannonRound, Tracer;
equation
  AIM9X = 6 * aircraft;
  Cannon = aircraft;
  Pylon = 4 * aircraft;
  CannonRound = 150 * aircraft;
  Tracer = 40 * aircraft;
end FleetBatches;
