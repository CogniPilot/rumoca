// SPDX-License-Identifier: Apache-2.0
// Sparse Newton force arithmetic from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonForceTranspose "Arithmetic for one sparse Newton block column"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  input Real jacobian = 0, force = 0, runningForce = 0, frictionForce = 0;
  input Boolean hasFriction = false;
  output Real contribution, seed;
protected
  function accumulateRow
    input Real components[3] "Jacobian entry, row force, and running force";
    output Real contribution;
  algorithm
    contribution := fusedMultiplyAdd(components[1], components[2], components[3]);
  end accumulateRow;

  function frictionSeed
    input Real force;
    input Boolean present;
    output Real seed;
  algorithm
    seed := if present then force else 0;
  end frictionSeed;

  Clock tick = Clock(1, 200);
equation
  when tick then
    contribution = accumulateRow({sample(jacobian), sample(force), sample(runningForce)});
    seed = frictionSeed(sample(frictionForce), sample(hasFriction));
  end when;
end Agibot089NewtonForceTranspose;
