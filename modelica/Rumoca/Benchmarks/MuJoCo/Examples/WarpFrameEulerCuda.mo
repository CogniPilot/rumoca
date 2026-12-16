// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpFrameEulerCuda "MicroDuck Euler replay from world frames and constraint rows"
  function evaluateSpatial "Calculate the inertias and motion axes in subtree coordinates"
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;

    input Real inertialPosition[17, 3], inertialOrientation[17, 4];
    input Real bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
    output Real center[17, 3], axes[21, 6], bodyInertia[17, 10];
  algorithm
    center := SpatialGeometry.subtreeCenters(inertialPosition, bodyMass, subtreeMass, Layout.subtreeSize);
    bodyInertia := SpatialGeometry.bodyInertias(inertialPosition, inertialOrientation, bodyMass,
      principalInertia, center, Layout.bodyRoot);
    axes := SpatialGeometry.motionAxes(bodyOrientation, jointAnchor, jointAxis, center, Layout.bodyRoot,
      Layout.jointBody, Layout.jointType, Layout.velocityStart, 21);
  end evaluateSpatial;

  function evaluateStep
    input Real inertialPosition[17, 3], inertialOrientation[17, 4];
    input Real bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
    input Real armature[21], gravity[3], applied[21];
    input Real jacobian[16, 24], previous[21];
    input Real aref[16], D[16], tolerance, lineTolerance;
    input Real position[22], velocity[21], damping[21], stepSize;
    input Integer activeRows;
    input Boolean damped;
    output Real center[17, 3], axes[21, 6], bodyInertia[17, 10];
    output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
  algorithm
    (center, axes, bodyInertia) := evaluateSpatial(inertialPosition, inertialOrientation, bodyOrientation,
      jointAnchor, jointAxis, bodyMass, subtreeMass, principalInertia);
    (mass, bias, passive, smoothForce, smoothAcceleration, acceleration, force, generalizedForce, iterations,
      massAcceleration, nextPosition, nextVelocity, stepAcceleration) :=
      WarpSpatialEulerCuda.evaluateStep(axes, bodyInertia, armature, gravity, applied, jacobian,
        previous, aref, D, tolerance, lineTolerance, position, velocity, damping, stepSize, activeRows, damped);
  end evaluateStep;

  input Real inertialPosition[17, 3], inertialOrientation[17, 4];
  input Real bodyOrientation[17, 4], jointAnchor[16, 3], jointAxis[16, 3];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
  input Real armature[21], gravity[3], applied[21];
  input Real jacobian[16, 24], previous[21];
  input Real aref[16], D[16], tolerance, lineTolerance;
  input Real position[22], velocity[21], damping[21], stepSize;
  input Integer activeRows(start = 0);
  input Boolean damped(start = true);
  output Real center[17, 3], axes[21, 6], bodyInertia[17, 10];
  output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (center, axes, bodyInertia, mass, bias, passive, smoothForce, smoothAcceleration, acceleration, force,
      generalizedForce, iterations, massAcceleration, nextPosition, nextVelocity, stepAcceleration) =
      evaluateStep(sample(inertialPosition), sample(inertialOrientation), sample(bodyOrientation),
        sample(jointAnchor), sample(jointAxis), sample(bodyMass), sample(subtreeMass), sample(principalInertia),
        sample(armature), sample(gravity), sample(applied), sample(jacobian), sample(previous), sample(aref),
        sample(D), sample(tolerance), sample(lineTolerance), sample(position), sample(velocity), sample(damping),
        sample(stepSize), sample(activeRows), sample(damped));
  end when;
end WarpFrameEulerCuda;
