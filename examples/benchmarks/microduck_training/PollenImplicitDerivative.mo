// SPDX-License-Identifier: Apache-2.0
// Adapted from MuJoCo Warp 3.8.1, mujoco_warp/_src/derivative.py,
// _qderiv_actuator_passive and deriv_smooth_vel.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model PollenImplicitDerivative "Linear damping on joint motors for implicit-fast integration"
  import Integration = Rumoca.Benchmarks.MuJoCo.Warp.Integration;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  // With fixed gains, no actuator bias, no tendons and zero damping
  // polynomials, only the diagonal of d(force)/d(velocity) survives.
  // Warp starts from +0 and subtracts the damping. A zero coefficient
  // therefore leaves even a negative-zero input inertia bit intact.
  function roundedDiagonal
    input Real entry[2] "Mass matrix diagonal and damping coefficient";
    input Real stepSize;
    output Real value;
  algorithm
    value := if entry[2] == 0 then entry[1]
      else Integration.dampedDiagonal(entry[1],stepSize,entry[2]);
  end roundedDiagonal;

  function fusedDiagonal
    input Real entry[3] "Mass matrix diagonal, damping coefficient and step size";
    output Real value;
  algorithm
    value := if entry[2] == 0 then entry[1]
      else fusedMultiplyAdd(entry[3],entry[2],entry[1]);
  end fusedDiagonal;

  input Real diagonal = 1, damping = 0, stepSize = 0.005;
  output Real rounded = roundedDiagonal({diagonal,damping},stepSize);
  output Real fused = fusedDiagonal({diagonal,damping,stepSize});
end PollenImplicitDerivative;
