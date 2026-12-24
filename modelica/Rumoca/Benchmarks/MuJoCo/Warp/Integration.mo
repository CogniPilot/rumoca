// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package Integration "Euler state propagation in MuJoCo Warp arithmetic order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function advanceVelocity "Advance generalized velocities with one rounded multiply-add"
    input Real velocity[:];
    input Real acceleration[size(velocity, 1)];
    input Real stepSize;
    output Real next[size(velocity, 1)];
  algorithm
    for i in 1:size(velocity, 1) loop
      next[i] := fusedMultiplyAdd(acceleration[i], stepSize, velocity[i]);
    end for;
  end advanceVelocity;

  function advancePosition "Advance all joints with the new generalized velocity"
    input Real position[:];
    input Real velocity[:];
    input Integer jointType[:] "Warp joint codes: free, ball, slide and hinge are 0 through 3";
    input Integer positionStart[size(jointType, 1)] "One-based position start for each joint";
    input Integer velocityStart[size(jointType, 1)] "One-based velocity start for each joint";
    input Real stepSize;
    output Real next[size(position, 1)];
  protected
    Integer q;
    Integer v;
  algorithm
    next := position;
    for joint in 1:size(jointType, 1) loop
      q := positionStart[joint];
      v := velocityStart[joint];
      if jointType[joint] == 0 then
        for i in 0:2 loop
          next[q + i] := fusedMultiplyAdd(stepSize, velocity[v + i], position[q + i]);
        end for;
        next[q + 3:q + 6] := integrateQuaternion(position[q + 3:q + 6], velocity[v + 3:v + 5], stepSize);
      elseif jointType[joint] == 1 then
        next[q:q + 3] := integrateQuaternion(position[q:q + 3], velocity[v:v + 2], stepSize);
      else
        assert(jointType[joint] == 2 or jointType[joint] == 3, "Invalid Warp joint type");
        next[q] := position[q] + stepSize*velocity[v];
      end if;
    end for;
  end advancePosition;

  function scaleByStepSize
    input Real stepSize, rate;
    output Real increment;
  algorithm
    increment := stepSize*rate;
  end scaleByStepSize;

  function dampingIncrement "Return the value atomically added to the mass diagonal"
    input Real stepSize, derivative;
    output Real increment;
  algorithm
    increment := scaleByStepSize(stepSize, derivative);
  end dampingIncrement;

  function dampedDiagonal "Round the damping increment before adding it to inertia"
    input Real inertia, stepSize, derivative;
    output Real next;
  algorithm
    next := inertia + dampingIncrement(stepSize, derivative);
  end dampedDiagonal;

  function dampedInertia "Add diagonal damping before the Euler factorization"
    input Real mass[:];
    input Integer massRow[size(mass, 1)] "One-based row of each symmetric lower-triangle entry";
    input Integer massColumn[size(mass, 1)] "One-based column of each symmetric lower-triangle entry";
    input Real dampingDerivative[:] "Total joint and actuator damping derivative at each DOF";
    input Real stepSize;
    output Real upper[size(dampingDerivative, 1), size(dampingDerivative, 1)];
  protected
    Integer n = size(dampingDerivative, 1);
    Integer row;
    Integer column;
  algorithm
    upper := zeros(n, n);
    for entry in 1:size(mass, 1) loop
      row := massRow[entry];
      column := massColumn[entry];
      upper[column, row] := if row == column
        then dampedDiagonal(mass[entry], stepSize, dampingDerivative[row]) else mass[entry];
    end for;
  end dampedInertia;

  function angularSpeed
    input Real velocity[3];
    output Real speed;
  algorithm
    speed := sqrt(fusedMultiplyAdd(velocity[3], velocity[3],
      fusedMultiplyAdd(velocity[1], velocity[1], velocity[2]*velocity[2])));
  end angularSpeed;

  function angularAxis
    input Real speed;
    input Real velocity[3];
    output Real axis[3];
  algorithm
    axis := if speed > 0.0 then {velocity[1]/speed, velocity[2]/speed, velocity[3]/speed}
                           else {0.0, 0.0, 0.0};
  end angularAxis;

  function rotationIncrement
    input Real angle;
    input Real axis[3];
    output Real increment[4];
  algorithm
    increment := QuaternionKinematics.axisAngle(axis, angle*0.5);
  end rotationIncrement;

  function normalizeIntegratedQuaternion
    input Real q[4];
    output Real unit[4];
  algorithm
    unit := QuaternionKinematics.normalizeQuaternion(q);
  end normalizeIntegratedQuaternion;

  function integrateQuaternion "Advance a scalar-first quaternion using local angular velocity"
    input Real q[4] "Scalar-first quaternion";
    input Real angularVelocity[3];
    input Real stepSize;
    output Real next[4];
  protected
    Real speed;
    Real axis[3];
    Real increment[4];
    Real unit[4];
    Real product[4];
  algorithm
    speed := angularSpeed(angularVelocity);
    axis := angularAxis(speed, angularVelocity);
    increment := rotationIncrement(scaleByStepSize(stepSize, speed), axis);
    unit := normalizeIntegratedQuaternion(q);
    product := QuaternionKinematics.multiplyQuaternion(unit, increment);
    next := normalizeIntegratedQuaternion(product);
  end integrateQuaternion;

  annotation(Documentation(info = "<html>
<p>The product and reduction order encodes the fused Float32 CUDA path
of MuJoCo Warp's quaternion integration. Select binary32 arithmetic
for this typed function when matching that execution path.</p>
<p>The quaternion vector layout is scalar-first. The zero-length quaternion
case follows the four-component fallback returned by Warp normalization.</p>
<p>Joint offsets refer to the position and velocity layouts independently.
The position update fuses free-joint translation and uses separate rounding
for scalar joints. The damping diagonal also rounds its increment before
adding it to the inertia entry.</p>
</html>"));
end Integration;
