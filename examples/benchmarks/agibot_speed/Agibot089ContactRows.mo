// SPDX-License-Identifier: Apache-2.0
// Continuous rigid-contact row arithmetic adapted from MuJoCo Warp 4.1.0, constraint.py.
// Copyright 2025 The Newton Developers.
model Agibot089ContactRows "Continuous pyramidal contact row parameters for SONIC 089"
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function evaluateContact
    input Real distance, margin, velocity, inverseWeight, friction, inverseSqrtRatio, stepSize;
    input Real solref[2], solimp[5];
    input Boolean pyramidal, referenceSafe;
    output Real row[3] "Inverse regularization, reference acceleration, and stored position";
  protected
    Real gap, weight, parameters[3];
  algorithm
    gap := distance - margin;
    weight := if pyramidal then ContactRows.pyramidalInverseWeight(inverseWeight, friction, inverseSqrtRatio)
      else inverseWeight;
    parameters := ContactRows.stiffnessDampingImpedance(solref, solimp, gap, stepSize, referenceSafe);
    row[1] := 1/max(weight*(1 - parameters[3])/parameters[3], 1e-15);
    row[2] := fusedMultiplyAdd(-parameters[1]*parameters[3], gap, -parameters[2]*velocity);
    row[3] := gap + margin;
  end evaluateContact;

  function accumulateVelocity
    input Real coefficient, speed, previous;
    output Real value;
  algorithm
    value := fusedMultiplyAdd(coefficient, speed, previous);
  end accumulateVelocity;

  function pairWeight
    input Real first, second;
    output Real value;
  algorithm
    value := first + second;
  end pairWeight;

  input Real distance = 0, margin = 0, velocity = 0, inverseWeight = 1, friction = 1;
  input Real inverseSqrtRatio = 1, stepSize = 0.005;
  input Real solref[2] = {0.02, 1};
  input Real solimp[5] = {0.9, 0.95, 0.001, 0.5, 2};
  input Boolean pyramidal = true, referenceSafe = true;
  input Real coefficient = 0, speed = 0, previous = 0, firstWeight = 0, secondWeight = 0;
  output Real row[3] = evaluateContact(distance, margin, velocity, inverseWeight, friction,
    inverseSqrtRatio, stepSize, solref, solimp, pyramidal, referenceSafe);
  output Real nextVelocity = accumulateVelocity(coefficient, speed, previous);
  output Real inversePairWeight = pairWeight(firstWeight, secondWeight);
end Agibot089ContactRows;
