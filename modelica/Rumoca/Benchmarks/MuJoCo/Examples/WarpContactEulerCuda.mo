// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpContactEulerCuda "MicroDuck Euler replay from joint state and geometric contact"
  function evaluateWithFrames
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;

    input Real bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
    input Real inertialPosition[17, 3], inertialOrientation[17, 4];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
    input Real armature[21], gravity[3], applied[21];
    input Real contactPoint[3], contactFrame[3, 3], distance, margin;
    input Real friction[5], solref[2], solimp[5], inverseSqrtRatio;
    input Real previous[21], tolerance, lineTolerance;
    input Real position[22], velocity[21], damping[21], stepSize;
    input Integer body1, body2, contactDimension;
    input Boolean eligible, referenceSafe, damped;
    input Boolean useNewton = true;
    input Boolean elliptic = false;
    input Real solrefFriction[2] = zeros(2);
    input Integer rowTileWidth = 8;
    output Real jacobian[16, 24], rowVelocity[16], aref[16], D[16];
    output Integer activeRows;
    output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
  protected
    Real center[17, 3], axes[21, 6], bodyInertia[17, 10];
    Integer coneWidth[16];
    Real coneFriction[16, 5];
  algorithm
    (center, axes, bodyInertia) := WarpFrameEulerCuda.evaluateSpatial(inertialPosition, inertialOrientation,
      bodyOrientation, jointAnchor, jointAxis, bodyMass, subtreeMass, principalInertia);
    (jacobian, rowVelocity, aref, D, activeRows, coneWidth, coneFriction) := ContactRows.assemble(center,
      Layout.bodyRoot, axes, Layout.bodyAffects, velocity, inverseWeight, [body1, body2], {eligible},
      {contactDimension}, {contactPoint}, {contactFrame}, {distance}, {margin}, {friction}, {solref},
      {solimp}, inverseSqrtRatio, stepSize, referenceSafe, 16, 24, elliptic, {solrefFriction});
    (mass, bias, passive, smoothForce, smoothAcceleration, acceleration, force, generalizedForce, iterations,
      massAcceleration, nextPosition, nextVelocity, stepAcceleration) :=
      WarpSpatialEulerCuda.evaluateStep(axes, bodyInertia, armature, gravity, applied, jacobian,
        previous, aref, D, tolerance, lineTolerance, position, velocity, damping, stepSize, activeRows,
        damped, useNewton, elliptic, coneWidth, coneFriction, inverseSqrtRatio, rowTileWidth);
  end evaluateWithFrames;

  function evaluateStep
    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3], referencePosition[22];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
    input Real armature[21], gravity[3], applied[21];
    input Real contactPoint[3], contactFrame[3, 3], distance, margin;
    input Real friction[5], solref[2], solimp[5], inverseSqrtRatio;
    input Real previous[21], tolerance, lineTolerance;
    input Real position[22], velocity[21], damping[21], stepSize;
    input Integer body1, body2, contactDimension;
    input Boolean eligible, referenceSafe, damped;
    output Real jacobian[16, 24], rowVelocity[16], aref[16], D[16];
    output Integer activeRows;
    output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
  protected
    Real bodyPosition[17, 3], bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
    Real inertialPosition[17, 3], inertialOrientation[17, 4];
  algorithm
    (bodyPosition, bodyOrientation, jointAnchor, jointAxis, inertialPosition, inertialOrientation) :=
      WarpPositionEulerCuda.evaluateFrames(localPosition, localOrientation, localCenter, localPrincipalOrientation,
        localAnchor, localAxis, referencePosition, position);
    (jacobian, rowVelocity, aref, D, activeRows, mass, bias, passive, smoothForce, smoothAcceleration,
      acceleration, force, generalizedForce, iterations, massAcceleration, nextPosition, nextVelocity,
      stepAcceleration) := evaluateWithFrames(bodyOrientation, jointAnchor, jointAxis, inertialPosition,
        inertialOrientation, bodyMass, subtreeMass, principalInertia, inverseWeight, armature, gravity, applied,
        contactPoint, contactFrame, distance, margin, friction, solref, solimp, inverseSqrtRatio,
        previous, tolerance, lineTolerance, position, velocity, damping, stepSize, body1, body2,
        contactDimension, eligible, referenceSafe, damped);
  end evaluateStep;

  input Real localPosition[17, 3], localOrientation[17, 4];
  input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
  input Real localAnchor[16, 3], localAxis[16, 3], referencePosition[22];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
  input Real armature[21], gravity[3], applied[21];
  input Real contactPoint[3], contactFrame[3, 3], distance, margin;
  input Real friction[5], solref[2], solimp[5], inverseSqrtRatio;
  input Real previous[21], tolerance, lineTolerance;
  input Real position[22], velocity[21], damping[21], stepSize;
  input Integer body1(start = 1), body2(start = 1), contactDimension(start = 1);
  input Boolean eligible(start = false), referenceSafe(start = true), damped(start = true);
  output Real jacobian[16, 24], rowVelocity[16], aref[16], D[16];
  output Integer activeRows;
  output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (jacobian, rowVelocity, aref, D, activeRows, mass, bias, passive, smoothForce, smoothAcceleration, acceleration,
      force, generalizedForce, iterations, massAcceleration, nextPosition, nextVelocity, stepAcceleration) =
      evaluateStep(sample(localPosition), sample(localOrientation), sample(localCenter),
        sample(localPrincipalOrientation), sample(localAnchor), sample(localAxis), sample(referencePosition),
        sample(bodyMass), sample(subtreeMass), sample(principalInertia), sample(inverseWeight),
        sample(armature), sample(gravity), sample(applied), sample(contactPoint), sample(contactFrame),
        sample(distance), sample(margin), sample(friction), sample(solref), sample(solimp), sample(inverseSqrtRatio),
        sample(previous), sample(tolerance), sample(lineTolerance), sample(position), sample(velocity), sample(damping),
        sample(stepSize), sample(body1), sample(body2), sample(contactDimension), sample(eligible), sample(referenceSafe),
        sample(damped));
  end when;
end WarpContactEulerCuda;
