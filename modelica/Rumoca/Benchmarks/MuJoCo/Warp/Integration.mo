// SPDX-License-Identifier: Apache-2.0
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
        then mass[entry] + stepSize*dampingDerivative[row] else mass[entry];
    end for;
  end dampedInertia;

  function integrateQuaternion "Advance a scalar-first quaternion using local angular velocity"
    input Real q[4] "Scalar-first quaternion";
    input Real angularVelocity[3];
    input Real stepSize;
    output Real next[4];
  protected
    Real speed;
    Real axis[3];
    Real halfAngle;
    Real increment[4];
    Real unit[4];
    Real product[4];
  algorithm
    speed := sqrt(fusedMultiplyAdd(angularVelocity[3], angularVelocity[3],
      fusedMultiplyAdd(angularVelocity[1], angularVelocity[1], angularVelocity[2]*angularVelocity[2])));
    axis := zeros(3);
    if speed > 0 then
      for i in 1:3 loop
        axis[i] := angularVelocity[i]/speed;
      end for;
    end if;
    halfAngle := (stepSize*speed)*0.5;
    increment := QuaternionKinematics.axisAngle(axis, halfAngle);
    unit := QuaternionKinematics.normalizeQuaternion(q);
    product := QuaternionKinematics.multiplyQuaternion(unit, increment);
    next := QuaternionKinematics.normalizeQuaternion(product);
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
