// SPDX-License-Identifier: Apache-2.0
// Scalar friction and limit equations adapted from MuJoCo Warp 4.1.0, constraint.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089JointRows "Continuous sparse DOF friction and hinge/slide limit row arithmetic"
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function limitDistances
    input Real position, lower, upper, margin;
    output Real distances[4] "Lower and upper distance, lower active flag, active row count";
  algorithm
    distances[1] := position - lower;
    distances[2] := upper - position;
    distances[3] := if distances[1] < margin then 1 else 0;
    distances[4] := distances[3] + (if distances[2] < margin then 1 else 0);
  end limitDistances;

  function evaluate
    input Real gap, margin, velocity, inverseWeight, stepSize;
    input Real solref[2], solimp[5];
    input Boolean frictionRow, referenceSafe;
    output Real row[3] "Inverse regularization, reference acceleration, and stored position";
  protected
    Real parameters[3];
  algorithm
    parameters := ContactRows.stiffnessDampingImpedance(solref, solimp, gap, stepSize, referenceSafe);
    row[1] := 1/max(inverseWeight*(1 - parameters[3])/parameters[3], 1e-15);
    row[2] := if frictionRow then fusedMultiplyAdd(-parameters[2], velocity, 0.0)
      else fusedMultiplyAdd(-parameters[1]*parameters[3], gap, -parameters[2]*velocity);
    row[3] := gap + margin;
  end evaluate;

  function hasFriction
    input Real loss;
    output Boolean active;
  algorithm
    active := loss > 0;
  end hasFriction;

  function limitRow
    input Real distances[4], margin, jointVelocity, inverseWeight, stepSize;
    input Real solref[2], solimp[5];
    input Boolean second, referenceSafe;
    output Real values[5] "D, reference acceleration, position, Jacobian entry, row velocity";
  protected
    Boolean lower;
    Real gap;
  algorithm
    lower := distances[3] <> 0 and not second;
    values[4] := if lower then 1 else -1;
    values[5] := values[4]*jointVelocity;
    gap := (if lower then distances[1] else distances[2]) - margin;
    values[1:3] := evaluate(gap, margin, values[5], inverseWeight, stepSize,
      solref, solimp, false, referenceSafe);
  end limitRow;

  input Real qpos = 0, lower = -1, upper = 1, margin = 0;
  input Real gap = 0, velocity = 0, inverseWeight = 1, stepSize = 0.005;
  input Real solref[2] = {0.02, 1};
  input Real solimp[5] = {0.9, 0.95, 0.001, 0.5, 2};
  input Boolean frictionRow = false, referenceSafe = true;
  input Real loss = 0;
  input Boolean second = false;
  output Boolean active = hasFriction(loss);
  output Real distances[4] = limitDistances(qpos, lower, upper, margin);
  output Real limit[5] = limitRow(distances, margin, velocity, inverseWeight, stepSize,
    solref, solimp, second, referenceSafe);
  output Real row[3] = evaluate(gap, margin, velocity, inverseWeight, stepSize, solref, solimp,
    frictionRow, referenceSafe);
end Agibot089JointRows;
