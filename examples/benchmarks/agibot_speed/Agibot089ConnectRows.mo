// SPDX-License-Identifier: Apache-2.0
// Connect constraint equations adapted from MuJoCo Warp 4.1.0, constraint.py and support.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089ConnectRows "Sparse body connect rows for the SONIC 089 closed loops"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Spatial = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function anchorPoint
    input Real position[3], orientation[4], localAnchor[3];
    output Real point[3];
  protected
    Real matrix[3, 3];
  algorithm
    matrix := Frames.rotationMatrix(orientation);
    for i in 1:3 loop
      point[i] := position[i] + fusedMultiplyAdd(matrix[i, 3], localAnchor[3],
        fusedMultiplyAdd(matrix[i, 1], localAnchor[1], matrix[i, 2]*localAnchor[2]));
    end for;
  end anchorPoint;

  function pairInputs
    input Real point1[3], point2[3], weight1, weight2;
    output Real pair[4] "Gap in world axes and inverse translational weight";
  algorithm
    pair[1:3] := point1 - point2;
    pair[4] := weight1 + weight2;
  end pairInputs;

  function advanceSupport "Merge both chains, keeping common ancestors once"
    input Integer first, second, parent1, parent2;
    output Integer next[3] "Current column and the two remaining chain heads";
  algorithm
    next[1] := max(first, second);
    next[2] := if first == next[1] then parent1 else first;
    next[3] := if second == next[1] then parent2 else second;
  end advanceSupport;

  function quaternionDof
    input Integer jointType, jointStart, dof;
    output Boolean rotation;
  algorithm
    rotation := jointType == 1 or (jointType == 0 and dof >= jointStart + 3);
  end quaternionDof;

  function pointAxis
    input Real point[3], center[3], bodyVelocity[6], axis[6], derivative[6];
    input Boolean affects;
    output Real motion[6] "Linear Jacobian and its time derivative";
  protected
    Real offset[3], linearVelocity[3], firstCorrection[3], secondCorrection[3];
  algorithm
    motion := zeros(6);
    if affects then
      offset := point - center;
      linearVelocity := bodyVelocity[4:6] - Spatial.crossProduct(offset, bodyVelocity[1:3]);
      motion[1:3] := axis[4:6] + Spatial.crossProduct(axis[1:3], offset);
      firstCorrection := Spatial.crossProduct(derivative[1:3], offset);
      secondCorrection := Spatial.crossProduct(axis[1:3], linearVelocity);
      motion[4:6] := derivative[4:6] + firstCorrection + secondCorrection;
    end if;
  end pointAxis;

  function column
    input Real axis[6], axisDerivative[6], axisBodyVelocity[6];
    input Real point1[3], point2[3], center1[3], center2[3], bodyVelocity1[6], bodyVelocity2[6];
    input Real accumulated[6], velocity;
    input Boolean affects1, affects2, quaternionAxis;
    output Real result[9] "Jacobian column followed by accumulated J*v and der(J)*v";
  protected
    Real derivative[6], first[6], second[6], difference[6];
  algorithm
    derivative := axisDerivative;
    if quaternionAxis then
      derivative[1:3] := Spatial.crossProduct(axisBodyVelocity[1:3], axis[1:3]);
      derivative[4:6] := Spatial.crossProduct(axisBodyVelocity[4:6], axis[1:3])
        + Spatial.crossProduct(axisBodyVelocity[1:3], axis[4:6]);
    end if;
    first := pointAxis(point1, center1, bodyVelocity1, axis, derivative, affects1);
    second := pointAxis(point2, center2, bodyVelocity2, axis, derivative, affects2);
    difference := first - second;
    result[1:3] := difference[1:3];
    for i in 1:6 loop
      result[3 + i] := fusedMultiplyAdd(difference[i], velocity, accumulated[i]);
    end for;
  end column;

  function evaluate
    input Real gap[3], velocity[3], accelerationShift[3], inverseWeight, stepSize;
    input Real solref[2], solimp[5];
    input Boolean referenceSafe;
    output Real row[7] "Inverse regularization, three reference accelerations, three stored positions";
  protected
    Real distance, parameters[3];
  algorithm
    distance := sqrt(fusedMultiplyAdd(gap[3], gap[3], fusedMultiplyAdd(gap[2], gap[2], gap[1]*gap[1])));
    parameters := ContactRows.stiffnessDampingImpedance(solref, solimp, distance, stepSize, referenceSafe);
    row[1] := 1/max(inverseWeight*(1 - parameters[3])/parameters[3], 1e-15);
    for i in 1:3 loop
      row[1 + i] := fusedMultiplyAdd(-parameters[1]*parameters[3], gap[i], -parameters[2]*velocity[i])
        - accelerationShift[i];
      row[4 + i] := gap[i] + 0.0;
    end for;
  end evaluate;

  input Real position[3] = zeros(3), orientation[4] = {1, 0, 0, 0}, localAnchor[3] = zeros(3);
  input Real axis[6] = zeros(6), axisDerivative[6] = zeros(6), axisBodyVelocity[6] = zeros(6);
  input Real point1[3] = zeros(3), point2[3] = zeros(3), center1[3] = zeros(3), center2[3] = zeros(3);
  input Real bodyVelocity1[6] = zeros(6), bodyVelocity2[6] = zeros(6), accumulated[6] = zeros(6), velocity = 0;
  input Boolean affects1 = false, affects2 = false, quaternionAxis = false;
  input Real gap[3] = zeros(3), rowVelocity[3] = zeros(3), accelerationShift[3] = zeros(3);
  input Real inverseWeight = 1, stepSize = 0.005, solref[2] = {0.02, 1};
  input Real solimp[5] = {0.9999, 0.9999, 0.001, 0.5, 2};
  input Boolean referenceSafe = true;
  input Real weight1 = 1, weight2 = 0;
  input Integer first = -1, second = -1, parent1 = -1, parent2 = -1;
  input Integer jointType = 3, jointStart = 0, dof = 0;
  output Real anchor[3] = anchorPoint(position, orientation, localAnchor);
  output Real pair[4] = pairInputs(point1, point2, weight1, weight2);
  output Integer support[3] = advanceSupport(first, second, parent1, parent2);
  output Boolean rotation = quaternionDof(jointType, jointStart, dof);
  output Real result[9] = column(axis, axisDerivative, axisBodyVelocity, point1, point2, center1, center2,
    bodyVelocity1, bodyVelocity2, accumulated, velocity, affects1, affects2, quaternionAxis);
  output Real row[7] = evaluate(gap, rowVelocity, accelerationShift, inverseWeight, stepSize, solref, solimp,
    referenceSafe);
end Agibot089ConnectRows;
