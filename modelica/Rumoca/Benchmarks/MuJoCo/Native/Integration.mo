// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Native;
package Integration "Coordinate updates in MuJoCo arithmetic order"
  function angularStep "Advance a scalar-first quaternion with MuJoCo 4.1 native arithmetic"
    input Real orientation[4] "Current orientation";
    input Real angularVelocity[3](each unit = "rad/s") "Angular velocity in body coordinates";
    input Real step(unit = "s") "Time increment";
    output Real nextOrientation[4];
  protected
    Real speed(unit = "rad/s");
    Real axis[3];
    Real angle(unit = "rad");
    Real sine;
    Real delta[4];
  algorithm
    speed := sqrt((angularVelocity[1]*angularVelocity[1]
      + angularVelocity[2]*angularVelocity[2]) + angularVelocity[3]*angularVelocity[3]);
    angle := step*speed;
    if angle == 0 then
      delta := {1, 0, 0, 0};
    else
      axis := if speed < minimumNorm then {1, 0, 0} else angularVelocity*(1/speed);
      sine := sin(0.5*angle);
      delta := {cos(0.5*angle), axis[1]*sine, axis[2]*sine, axis[3]*sine};
    end if;
    nextOrientation := product(normalize(orientation), delta);
    annotation(Documentation(info = "<html>
<p>Implements the floating-point operation order of
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_util_spatial.c\">MuJoCo 4.1.0's native quaternion integration</a>.
The input quaternion is normalized before applying the body-frame
increment. The quaternion product groups pairs of rounded products in
the same order as the native implementation.</p>
</html>"));
  end angularStep;

  function floatingEuler "Advance a free root and scalar joints with MuJoCo 4.1 native Euler"
    input Real position[size(velocity, 1) + 1]
      "World translation, scalar-first quaternion, then scalar joint positions";
    input Real velocity[:] "World translation rate, body angular velocity, then scalar joint rates";
    input Real acceleration[size(velocity, 1)] "Acceleration after the constraint solve";
    input Real packedMass[:] "Lower triangle in MuJoCo row order with the diagonal last";
    input Integer rowStart[size(velocity, 1) + 1] "One-based packed row offsets";
    input Integer column[size(packedMass, 1)] "One-based column per packed entry";
    input Real smoothForce[size(velocity, 1)] "Generalized force before constraints";
    input Real constraintForce[size(velocity, 1)] "Generalized constraint force";
    input Real dampingDerivative[size(velocity, 1)] "Positive sign convention for the damping slope";
    input Boolean implicitDamping "Use MuJoCo's implicit damping branch";
    input Real step(unit = "s");
    output Real positionNext[size(position, 1)];
    output Real velocityNext[size(velocity, 1)];
  protected
    Real effectiveMass[size(packedMass, 1)];
    Real effectiveAcceleration[size(velocity, 1)];
    Integer diagonal;
    Boolean solved;
  algorithm
    assert(size(velocity, 1) >= 6, "A free root requires six generalized velocities");
    if implicitDamping then
      effectiveMass := packedMass;
      for i in 1:size(velocity, 1) loop
        diagonal := rowStart[i + 1] - 1;
        effectiveMass[diagonal] := packedMass[diagonal] + step*dampingDerivative[i];
      end for;
      (effectiveAcceleration, solved) := TreeInertia.solve(effectiveMass,
        smoothForce + constraintForce, rowStart, column);
      assert(solved, "Implicit Euler requires a positive-definite damped inertia");
    else
      effectiveAcceleration := acceleration;
    end if;
    velocityNext := velocity + step*effectiveAcceleration;
    positionNext[1:3] := position[1:3] + step*velocityNext[1:3];
    positionNext[4:7] := angularStep(position[4:7], velocityNext[4:6], step);
    positionNext[8:size(position, 1)] := position[8:size(position, 1)]
      + step*velocityNext[7:size(velocity, 1)];
    annotation(Documentation(info = "<html>
<p>Advances a model with one free root followed by scalar joints using
the Euler routine in
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_forward.c\">MuJoCo 4.1.0</a>.
For implicit damping the caller provides the damping derivative already
evaluated at the current velocity, including any actuator contribution.
The packed topology must be valid for the tree factorization and the
damped inertia must be positive definite.</p>
</html>"));
  end floatingEuler;

protected
  constant Real minimumNorm = 1e-15 "MuJoCo's minimum vector norm";

  function normalize "Normalize a quaternion using MuJoCo's pairwise norm"
    input Real q[4];
    output Real unitQuaternion[4];
  protected
    Real length;
  algorithm
    length := sqrt((q[1]*q[1] + q[2]*q[2]) + (q[3]*q[3] + q[4]*q[4]));
    if length < minimumNorm then
      unitQuaternion := {1, 0, 0, 0};
    elseif abs(length - 1) > minimumNorm then
      unitQuaternion := q*(1/length);
    else
      unitQuaternion := q;
    end if;
  end normalize;

  function product "Multiply scalar-first quaternions with pairwise summation"
    input Real left[4];
    input Real right[4];
    output Real q[4];
  algorithm
    q[1] := (left[1]*right[1] - left[2]*right[2]) + (-left[3]*right[3] - left[4]*right[4]);
    q[2] := (left[1]*right[2] + left[2]*right[1]) + (left[3]*right[4] - left[4]*right[3]);
    q[3] := (left[1]*right[3] - left[2]*right[4]) + (left[3]*right[1] + left[4]*right[2]);
    q[4] := (left[1]*right[4] + left[2]*right[3]) + (-left[3]*right[2] + left[4]*right[1]);
  end product;
end Integration;
