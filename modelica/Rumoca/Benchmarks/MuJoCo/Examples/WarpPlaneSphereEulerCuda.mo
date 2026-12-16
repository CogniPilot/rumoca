// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpPlaneSphereEulerCuda "MicroDuck Euler benchmark from joint state and servo action"
  import Rumoca.Benchmarks.MuJoCo.Warp.Cuda;

  function evaluateStep
    import Rumoca.Benchmarks.MuJoCo.Warp.PlaneSphere;
    import Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3], referencePosition[22];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
    input Real armature[21], gravity[3];
    input Real action[15], home[15], lower[15], upper[15], nominalDamping, stopDamping;
    input Real planePosition[3], planeOrientation[4], sphereOffset[3], radius, margin, gap;
    input Real friction[5], solref[2], solimp[5], inverseSqrtRatio;
    input Real previous[21], tolerance, lineTolerance;
    input Real position[22], velocity[21], stepSize, simulationTime;
    input Integer sphereBody, contactDimension;
    input Boolean collisionEnabled, referenceSafe, damped;
    input Boolean useNewton = true;
    input Boolean elliptic = false;
    input Real solrefFriction[2] = zeros(2);
    input Integer rowTileWidth = 8;
    output Real applied[21], damping[21];
    output Real sphereCenter[3], contactPoint[3], contactFrame[3, 3], distance;
    output Boolean detected;
    output Real jacobian[16, 24], rowVelocity[16], aref[16], D[16];
    output Integer activeRows, iterations;
    output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
    output Real acceleration[21], force[16], generalizedForce[21];
    output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21], nextTime;
  protected
    Real bodyPosition[17, 3], bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
    Real inertialPosition[17, 3], inertialOrientation[17, 4];
  algorithm
    (applied, damping) := MicroDuckDrive.command(action, home, lower, upper, position, velocity,
      nominalDamping, stopDamping);
    (bodyPosition, bodyOrientation, jointAnchor, jointAxis, inertialPosition, inertialOrientation) :=
      WarpPositionEulerCuda.evaluateFrames(localPosition, localOrientation, localCenter, localPrincipalOrientation,
        localAnchor, localAxis, referencePosition, position);
    if collisionEnabled then
      sphereCenter := QuaternionKinematics.transformPoint(bodyPosition[sphereBody, :],
        bodyOrientation[sphereBody, :], sphereOffset);
      (distance, contactPoint, contactFrame, detected) :=
        PlaneSphere.query(planePosition, planeOrientation, sphereCenter, radius, margin, gap);
    else
      sphereCenter := zeros(3);
      contactPoint := zeros(3);
      contactFrame := zeros(3, 3);
      distance := 0;
      detected := false;
    end if;
    (jacobian, rowVelocity, aref, D, activeRows, mass, bias, passive, smoothForce, smoothAcceleration,
      acceleration, force, generalizedForce, iterations, massAcceleration, nextPosition, nextVelocity,
      stepAcceleration) := WarpContactEulerCuda.evaluateWithFrames(bodyOrientation, jointAnchor, jointAxis,
        inertialPosition, inertialOrientation, bodyMass, subtreeMass, principalInertia, inverseWeight, armature,
        gravity, applied, contactPoint, contactFrame, distance, margin, friction, solref, solimp, inverseSqrtRatio,
        previous, tolerance, lineTolerance, position, velocity, damping, stepSize, 1, sphereBody,
        contactDimension, detected, referenceSafe, damped, useNewton, elliptic, solrefFriction, rowTileWidth);
    nextTime := simulationTime + stepSize;
  end evaluateStep;

  input Real localPosition[17, 3], localOrientation[17, 4];
  input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
  input Real localAnchor[16, 3], localAxis[16, 3], referencePosition[22];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3], inverseWeight[17];
  input Real armature[21], gravity[3];
  input Real action[15], home[15], lower[15], upper[15], nominalDamping, stopDamping;
  input Real planePosition[3], planeOrientation[4], sphereOffset[3], radius, margin, gap;
  input Real friction[5], solref[2], solimp[5], inverseSqrtRatio;
  input Real previous[21], tolerance, lineTolerance;
  input Real position[22], velocity[21], stepSize, simulationTime;
  input Integer sphereBody(start = 1), contactDimension(start = 1);
  input Boolean collisionEnabled(start = false), referenceSafe(start = true), damped(start = true);
  parameter Cuda.Method solver = Cuda.Method.Newton annotation(Evaluate = true);
  parameter Boolean elliptic = false "Use elliptic contact rows" annotation(Evaluate = true);
  input Real solrefFriction[2](each start = 0) "Optional reference for elliptic tangent rows";
  parameter Integer rowTileWidth(min = 1, max = 16) = 8 "Constraint contraction tile width for elliptic Newton"
    annotation(Evaluate = true);
  output Real applied[21], damping[21];
  output Real sphereCenter[3], contactPoint[3], contactFrame[3, 3], distance;
  output Boolean detected;
  output Real jacobian[16, 24], rowVelocity[16], aref[16], D[16];
  output Integer activeRows, iterations;
  output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
  output Real acceleration[21], force[16], generalizedForce[21];
  output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21], nextTime;
protected
  final parameter Boolean useNewton = solver == Cuda.Method.Newton annotation(Evaluate = true);
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (applied, damping, sphereCenter, contactPoint, contactFrame, distance, detected, jacobian, rowVelocity,
      aref, D, activeRows, iterations, mass, bias, passive, smoothForce, smoothAcceleration, acceleration, force,
      generalizedForce, massAcceleration, nextPosition, nextVelocity, stepAcceleration, nextTime) =
      evaluateStep(sample(localPosition), sample(localOrientation), sample(localCenter),
        sample(localPrincipalOrientation), sample(localAnchor), sample(localAxis), sample(referencePosition),
        sample(bodyMass), sample(subtreeMass), sample(principalInertia), sample(inverseWeight),
        sample(armature), sample(gravity), sample(action), sample(home), sample(lower), sample(upper),
        sample(nominalDamping), sample(stopDamping), sample(planePosition), sample(planeOrientation),
        sample(sphereOffset), sample(radius), sample(margin), sample(gap), sample(friction), sample(solref),
        sample(solimp), sample(inverseSqrtRatio), sample(previous), sample(tolerance), sample(lineTolerance),
        sample(position), sample(velocity), sample(stepSize), sample(simulationTime), sample(sphereBody),
        sample(contactDimension), sample(collisionEnabled), sample(referenceSafe), sample(damped), useNewton,
        elliptic, sample(solrefFriction), rowTileWidth);
  end when;
end WarpPlaneSphereEulerCuda;
