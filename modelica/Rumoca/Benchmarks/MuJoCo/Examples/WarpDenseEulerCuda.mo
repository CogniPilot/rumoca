// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpDenseEulerCuda "MicroDuck prepared Newton and Euler state replay"
  function evaluateStep
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    input Real mass[156], jacobian[16, 24], smooth[21], smoothForce[21], previous[21];
    input Real aref[16], D[16], tolerance, lineTolerance;
    input Real position[22], velocity[21], damping[21], stepSize;
    input Integer activeRows;
    input Boolean damped;
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
  algorithm
    (acceleration, force, generalizedForce, iterations, massAcceleration) :=
      WarpDenseCuda.evaluateSolve(mass, jacobian, smooth, smoothForce, previous, aref, D,
        tolerance, lineTolerance, activeRows);
    (nextPosition, nextVelocity, stepAcceleration) := Rumoca.Benchmarks.MuJoCo.Warp.Cuda.euler(
      position, velocity, Layout.jointType, Layout.positionStart, Layout.velocityStart, acceleration,
      massAcceleration, mass, Layout.massRow, Layout.massColumn, damping, stepSize, damped);
  end evaluateStep;

  input Real mass[156], jacobian[16, 24], smooth[21], smoothForce[21], previous[21];
  input Real aref[16], D[16], tolerance, lineTolerance;
  input Real position[22], velocity[21], damping[21], stepSize;
  input Integer activeRows(start = 0);
  input Boolean damped(start = true);
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21], nextPosition[22], nextVelocity[21], stepAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (acceleration, force, generalizedForce, iterations, massAcceleration, nextPosition, nextVelocity, stepAcceleration) =
      evaluateStep(sample(mass), sample(jacobian), sample(smooth), sample(smoothForce), sample(previous),
        sample(aref), sample(D), sample(tolerance), sample(lineTolerance), sample(position), sample(velocity),
        sample(damping), sample(stepSize), sample(activeRows), sample(damped));
  end when;
end WarpDenseEulerCuda;
