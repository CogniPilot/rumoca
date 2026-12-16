// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpPositionEulerCuda "MicroDuck Euler replay from joint state and constraint rows"
  function evaluateFrames "Calculate world body, joint, and inertial frames"
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3], referencePosition[22];
    input Real position[22];
    output Real bodyPosition[17, 3], bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
    output Real inertialPosition[17, 3], inertialOrientation[17, 4];
  algorithm
    (bodyPosition, bodyOrientation, jointAnchor, jointAxis) := QuaternionKinematics.worldFrames(position,
      referencePosition, Layout.bodyParent, Layout.bodyFirstJoint, Layout.bodyJointCount, Layout.jointType,
      Layout.positionStart, localPosition, localOrientation, localAnchor, localAxis);
    (inertialPosition, inertialOrientation) := QuaternionKinematics.inertialFrames(bodyPosition,
      bodyOrientation, localCenter, localPrincipalOrientation);
  end evaluateFrames;

  function evaluateStep
    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3], referencePosition[22];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
    input Real armature[21], gravity[3], applied[21];
    input Real jacobian[16, 24], previous[21];
    input Real aref[16], D[16], tolerance, lineTolerance;
    input Real position[22], velocity[21], damping[21], stepSize;
    input Integer activeRows;
    input Boolean damped;
    output Real bodyPosition[17, 3], bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
    output Real inertialPosition[17, 3], inertialOrientation[17, 4];
    output Real center[17, 3], axes[21, 6], bodyInertia[17, 10];
    output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
  algorithm
    (bodyPosition, bodyOrientation, jointAnchor, jointAxis, inertialPosition, inertialOrientation) :=
      evaluateFrames(localPosition, localOrientation, localCenter, localPrincipalOrientation,
        localAnchor, localAxis, referencePosition, position);
    (center, axes, bodyInertia, mass, bias, passive, smoothForce, smoothAcceleration, acceleration, force,
      generalizedForce, iterations, massAcceleration, nextPosition, nextVelocity, stepAcceleration) :=
      WarpFrameEulerCuda.evaluateStep(inertialPosition, inertialOrientation, bodyOrientation, jointAnchor,
        jointAxis, bodyMass, subtreeMass, principalInertia, armature, gravity, applied, jacobian, previous,
        aref, D, tolerance, lineTolerance, position, velocity, damping, stepSize, activeRows, damped);
  end evaluateStep;

  input Real localPosition[17, 3], localOrientation[17, 4];
  input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
  input Real localAnchor[16, 3], localAxis[16, 3], referencePosition[22];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
  input Real armature[21], gravity[3], applied[21];
  input Real jacobian[16, 24], previous[21];
  input Real aref[16], D[16], tolerance, lineTolerance;
  input Real position[22], velocity[21], damping[21], stepSize;
  input Integer activeRows(start = 0);
  input Boolean damped(start = true);
  output Real bodyPosition[17, 3], bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
  output Real inertialPosition[17, 3], inertialOrientation[17, 4];
  output Real center[17, 3], axes[21, 6], bodyInertia[17, 10];
  output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (bodyPosition, bodyOrientation, jointAnchor, jointAxis, inertialPosition, inertialOrientation,
      center, axes, bodyInertia, mass, bias, passive, smoothForce, smoothAcceleration, acceleration, force,
      generalizedForce, iterations, massAcceleration, nextPosition, nextVelocity, stepAcceleration) =
      evaluateStep(sample(localPosition), sample(localOrientation), sample(localCenter),
        sample(localPrincipalOrientation), sample(localAnchor), sample(localAxis), sample(referencePosition),
        sample(bodyMass), sample(subtreeMass), sample(principalInertia), sample(armature), sample(gravity),
        sample(applied), sample(jacobian), sample(previous), sample(aref), sample(D), sample(tolerance),
        sample(lineTolerance), sample(position), sample(velocity), sample(damping), sample(stepSize),
        sample(activeRows), sample(damped));
  end when;
end WarpPositionEulerCuda;
