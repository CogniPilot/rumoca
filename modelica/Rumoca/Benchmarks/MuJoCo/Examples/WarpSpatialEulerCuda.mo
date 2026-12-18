// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpSpatialEulerCuda "MicroDuck Euler replay from prepared spatial geometry and constraint rows"
  function evaluateStep
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;
    import Rumoca.Benchmarks.MuJoCo.Warp.Cuda;

    input Real axes[21, 6];
    input Real bodyInertia[17, 10];
    input Real armature[21];
    input Real gravity[3];
    input Real applied[21];
    input Real jacobian[16, 24], previous[21];
    input Real aref[16], D[16], tolerance, lineTolerance;
    input Real position[22], velocity[21], damping[21], stepSize;
    input Integer activeRows;
    input Boolean damped;
    input Boolean useNewton = true;
    input Boolean elliptic = false;
    input Integer coneWidth[16] = fill(0, 16);
    input Real coneFriction[16, 5] = zeros(16, 5);
    input Real muScale = 1;
    input Integer rowTileWidth = 8;
    output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
  protected
    Real bodyVelocity[17, 6];
    Real axisRate[21, 6];
    Real bodyAcceleration[17, 6];
    Real bodyWrench[17, 6];
    Real upper[21, 21];
  algorithm
    (bodyVelocity, axisRate) := RigidBody.velocityKinematics(axes, velocity, Layout.bodyParent,
      Layout.bodyFirstJoint, Layout.bodyJointCount, Layout.jointType, Layout.velocityStart);
    bodyAcceleration := RigidBody.bodyBiasAcceleration(axisRate, velocity, Layout.bodyParent,
      Layout.bodyFirstAxis, Layout.bodyAxisCount, gravity);
    bodyWrench := RigidBody.bodyBiasWrench(bodyInertia, bodyVelocity, bodyAcceleration);
    bias := RigidBody.generalizedBias(bodyWrench, Layout.subtreeSize, axes, Layout.axisBody);
    mass := RigidBody.packedInertia(bodyInertia, Layout.subtreeSize, axes, Layout.axisBody,
      armature, Layout.packedStart, Layout.massColumn);
    passive := RigidBody.linearDamping(velocity, damping);
    smoothForce := RigidBody.smoothForce(passive, bias, zeros(21), applied);
    (smoothAcceleration, upper) := Cuda.smoothAcceleration(mass, Layout.massRow, Layout.massColumn, smoothForce);
    if elliptic and useNewton then
      (acceleration, force, generalizedForce, iterations, massAcceleration) := Cuda.solveElliptic(
        mass, Layout.warpRowOffset, Layout.warpGather, Layout.massRow, Layout.massColumn,
        Layout.diagonal, jacobian, smoothAcceleration, smoothForce, previous, aref, D, activeRows,
        rowTileWidth, tolerance, lineTolerance, Layout.warpIterations, Layout.warpLineIterations,
        coneWidth = coneWidth, coneFriction = coneFriction, muScale = muScale);
    elseif elliptic then
      (acceleration, force, generalizedForce, iterations, massAcceleration) :=
        WarpDenseEllipticConjugateGradientCuda.evaluate(mass, upper, jacobian[:, 1:size(velocity, 1)],
          smoothAcceleration, smoothForce, previous, aref, D, coneFriction, muScale, tolerance,
          lineTolerance, frictionLoss = zeros(16), activeRows = activeRows, coneWidth = coneWidth,
          iterationLimit = Layout.warpIterations, sweepCapacity = Layout.warpIterations,
          lineIterationLimit = Layout.warpLineIterations, equalities = 0, frictionRows = 0);
    elseif useNewton then
      (acceleration, force, generalizedForce, iterations, massAcceleration) :=
        WarpDenseCuda.evaluateSolve(mass, jacobian, smoothAcceleration, smoothForce, previous, aref, D,
          tolerance, lineTolerance, activeRows);
    else
      (acceleration, force, generalizedForce, iterations, massAcceleration) :=
        WarpDenseConjugateGradientCuda.evaluateSolve(mass, upper, jacobian[:, 1:size(velocity, 1)], smoothAcceleration,
          smoothForce, previous, aref, D, tolerance, lineTolerance, activeRows);
    end if;
    (nextPosition, nextVelocity, stepAcceleration) := Cuda.euler(
      position, velocity, Layout.jointType, Layout.positionStart, Layout.velocityStart, acceleration,
      massAcceleration, mass, Layout.massRow, Layout.massColumn, damping, stepSize, damped);
  end evaluateStep;

  input Real axes[21, 6];
  input Real bodyInertia[17, 10];
  input Real armature[21];
  input Real gravity[3];
  input Real applied[21];
  input Real jacobian[16, 24], previous[21];
  input Real aref[16], D[16], tolerance, lineTolerance;
  input Real position[22], velocity[21], damping[21], stepSize;
  input Integer activeRows(start = 0);
  input Boolean damped(start = true);
  output Real mass[156], bias[21], passive[21], smoothForce[21], smoothAcceleration[21];
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (mass, bias, passive, smoothForce, smoothAcceleration, acceleration, force, generalizedForce, iterations,
      massAcceleration, nextPosition, nextVelocity, stepAcceleration) =
      evaluateStep(sample(axes), sample(bodyInertia), sample(armature), sample(gravity), sample(applied), sample(jacobian),
        sample(previous), sample(aref), sample(D), sample(tolerance), sample(lineTolerance), sample(position),
        sample(velocity), sample(damping), sample(stepSize), sample(activeRows), sample(damped));
  end when;
end WarpSpatialEulerCuda;
