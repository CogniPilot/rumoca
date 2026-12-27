// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model Probe "One independent point of a calibration grid"
  input Real x = 0.25;
  input Real scale = 0.9999;
  input Real offset = 0.0002;
  input Real iterations = 16 "Whole number of dependent updates from 0 to 128";
  output Real y;
equation
  y = chain(x, scale, offset, iterations);
end Probe;
