// SPDX-License-Identifier: Apache-2.0
model Agibot089MassProductRow "One thread of the SONIC 089 sparse inertia product"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;

  input Real mass[654] = zeros(654);
  input Integer rowOffset[62] = fill(0, 62);
  input Integer gather[1247] = fill(0, 1247);
  input Real vector[61] = zeros(61);
  input Integer row = 1;
  output Real product;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    product = Arithmetic.massProductRow(sample(mass), sample(rowOffset),
      sample(gather), sample(vector), sample(row));
  end when;
end Agibot089MassProductRow;
