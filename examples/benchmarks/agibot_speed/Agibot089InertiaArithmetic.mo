// SPDX-License-Identifier: Apache-2.0
model Agibot089InertiaArithmetic "Scalar Warp Cholesky arithmetic on the SONIC 089 inertia systems"
  import WarpCuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;

  function evaluate
    input Real mass[654];
    input Integer row[654];
    input Integer column[654];
    input Real rhs[61];
    output Real acceleration[61];
  algorithm
    (acceleration,) := WarpCuda.smoothAcceleration(mass, row, column, rhs);
  end evaluate;

  input Real mass[654] = zeros(654);
  input Integer row[654] = fill(1, 654);
  input Integer column[654] = fill(1, 654);
  input Real rhs[61] = zeros(61);
  output Real acceleration[61];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    acceleration = evaluate(sample(mass), sample(row), sample(column), sample(rhs));
  end when;
end Agibot089InertiaArithmetic;
