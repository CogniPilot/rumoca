// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model NativeEulerReplay "MicroDuck native Euler replay with one prepared pyramidal contact"
  import Rumoca.Benchmarks.MuJoCo.Native.Primal;

  function advance
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.Native.BLAS;
    import Rumoca.Benchmarks.MuJoCo.Native.Integration;
    import Rumoca.Benchmarks.MuJoCo.Native.PGS;
    import Rumoca.Benchmarks.MuJoCo.Native.Primal;

    input Real position[22], velocity[21], previous[21], damping[21];
    input Real mass[156], factor[156], inverseDiagonal[21], smoothForce[21], smoothAcceleration[21];
    input Real jacobian[:, 21], referenceAcceleration[size(jacobian, 1)];
    input Real inverseRegularization[size(jacobian, 1)], regularization[size(jacobian, 1)];
    input Real tolerance, searchTolerance, stepSize, simulationTime;
    input Integer iterationLimit, evaluationLimit;
    input Integer activeRows;
    input Boolean implicitDamping;
    input Boolean elliptic = false;
    input Real friction[max(1, size(jacobian, 1) - 1)] = zeros(max(1, size(jacobian, 1) - 1));
    input Real mu = 0;
    input Primal.Method solver = Primal.Method.Newton;
    output Real smoothResidual[size(jacobian, 1)], acceleration[21], force[size(jacobian, 1)], generalizedForce[21];
    output Integer iterations;
    output Real nextPosition[22], nextVelocity[21], nextTime;
  protected
    Integer rows = size(jacobian, 1);
    Integer coneRows = if elliptic then rows else 0;
    Integer coneDimensions[rows];
    Real coneFriction[rows, 5], coneMu[rows];
    Real metric[size(jacobian, 1), size(jacobian, 1)];
  algorithm
    if activeRows > 0 then
      smoothResidual := BLAS.residual(jacobian, smoothAcceleration, referenceAcceleration, activeRows);
      if solver == Primal.Method.ProjectedGaussSeidel then
        coneDimensions := fill(0, rows);
        coneFriction := zeros(rows, 5);
        coneMu := zeros(rows);
        if elliptic then
          coneDimensions[1] := activeRows;
          coneMu[1] := mu;
          for tangent in 1:min(size(friction, 1), 5) loop
            coneFriction[1, tangent] := friction[tangent];
          end for;
        end if;
        metric := PGS.projectMetric(factor, Layout.massColumn, Layout.diagonal, jacobian, regularization, activeRows);
        (, force,, iterations, generalizedForce, acceleration,) := PGS.solvePrepared(
          metric, jacobian, referenceAcceleration, smoothResidual, inverseRegularization, regularization,
          zeros(size(jacobian, 1)), mass, factor, inverseDiagonal, Layout.massColumn, Layout.diagonal,
          smoothAcceleration, previous, tolerance, activeRows, 0, 0, iterationLimit, sweepCapacity = iterationLimit,
          coneDimensions = coneDimensions[1:coneRows], coneFriction = coneFriction[1:coneRows, :],
          coneMu = coneMu[1:coneRows]);
      else
        (acceleration, force, generalizedForce, iterations) := Primal.solve(
          mass, Layout.massColumn, Layout.diagonal, factor, inverseDiagonal, jacobian, smoothAcceleration, smoothForce,
          previous, referenceAcceleration, smoothResidual, inverseRegularization, regularization,
          tolerance, searchTolerance, iterationLimit, evaluationLimit, elliptic = elliptic,
          friction = friction, mu = mu, useNewton = solver == Primal.Method.Newton, activeRows = activeRows);
      end if;
    else
      smoothResidual := zeros(size(jacobian, 1));
      acceleration := smoothAcceleration;
      force := zeros(size(jacobian, 1));
      generalizedForce := zeros(21);
      iterations := 0;
    end if;
    (nextPosition, nextVelocity) := Integration.floatingEuler(position, velocity, acceleration, mass,
      Layout.packedStart, Layout.massColumn, smoothForce, generalizedForce, damping, implicitDamping, stepSize);
    nextTime := simulationTime + stepSize;
  end advance;

  function evaluateStep
    input Real position[22], velocity[21], referencePosition[22], previous[21];
    input Real localPosition[17, 3], localOrientation[17, 4];
    input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
    input Real localAnchor[16, 3], localAxis[16, 3];
    input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
    input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
    input Real jacobian[4, 21], referenceAcceleration[4], inverseRegularization[4], regularization[4];
    input Real tolerance, searchTolerance, stepSize, simulationTime;
    input Integer frameAlignment[17];
    input Integer iterationLimit, evaluationLimit;
    input Boolean contactActive, implicitDamping;
    input Primal.Method solver;
    output Real mass[156], factor[156], inverseDiagonal[21], bias[21], smoothForce[21], smoothAcceleration[21];
    output Real smoothResidual[4], acceleration[21], force[4], generalizedForce[21];
    output Integer iterations;
    output Real nextPosition[22], nextVelocity[21], nextTime;
  algorithm
    (,,,,,,,,,,,,,, mass, factor, inverseDiagonal, bias,,, smoothForce, smoothAcceleration) :=
      NativeSmoothDynamics.evaluate(position, velocity, referencePosition, localPosition, localOrientation,
        localCenter, localPrincipalOrientation, localAnchor, localAxis, bodyMass, subtreeMass, principalInertia,
        armature, gravity, damping, applied, actuator, frameAlignment);
    (smoothResidual, acceleration, force, generalizedForce, iterations, nextPosition, nextVelocity, nextTime) :=
      advance(position, velocity, previous, damping, mass, factor, inverseDiagonal, smoothForce,
        smoothAcceleration, jacobian, referenceAcceleration, inverseRegularization, regularization, tolerance,
        searchTolerance, stepSize, simulationTime, iterationLimit, evaluationLimit,
        if contactActive then size(jacobian, 1) else 0, implicitDamping,
        solver = solver);
  end evaluateStep;

  input Real position[22], velocity[21], referencePosition[22], previous[21];
  input Real localPosition[17, 3], localOrientation[17, 4];
  input Real localCenter[17, 3], localPrincipalOrientation[17, 4];
  input Real localAnchor[16, 3], localAxis[16, 3];
  input Real bodyMass[17], subtreeMass[17], principalInertia[17, 3];
  input Real armature[21], gravity[3], damping[21], applied[21], actuator[21];
  input Real jacobian[4, 21], referenceAcceleration[4], inverseRegularization[4], regularization[4];
  input Real tolerance, searchTolerance, stepSize, simulationTime;
  input Integer frameAlignment[17];
  parameter Integer iterationLimit = 24 annotation(Evaluate = true);
  parameter Integer evaluationLimit = 56 annotation(Evaluate = true);
  parameter Primal.Method solver = Primal.Method.Newton annotation(Evaluate = true);
  input Boolean contactActive(start = false), implicitDamping(start = true);
  output Real mass[156], factor[156], inverseDiagonal[21], bias[21], smoothForce[21], smoothAcceleration[21];
  output Real smoothResidual[4], acceleration[21], force[4], generalizedForce[21];
  output Integer iterations;
  output Real nextPosition[22], nextVelocity[21], nextTime;
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (mass, factor, inverseDiagonal, bias, smoothForce, smoothAcceleration, smoothResidual,
      acceleration, force, generalizedForce, iterations, nextPosition, nextVelocity, nextTime) =
      evaluateStep(sample(position), sample(velocity), sample(referencePosition), sample(previous),
        sample(localPosition), sample(localOrientation), sample(localCenter), sample(localPrincipalOrientation),
        sample(localAnchor), sample(localAxis), sample(bodyMass), sample(subtreeMass), sample(principalInertia),
        sample(armature), sample(gravity), sample(damping), sample(applied), sample(actuator), sample(jacobian),
        sample(referenceAcceleration), sample(inverseRegularization), sample(regularization), sample(tolerance),
        sample(searchTolerance), sample(stepSize), sample(simulationTime), sample(frameAlignment),
        iterationLimit, evaluationLimit, sample(contactActive), sample(implicitDamping), solver);
  end when;
end NativeEulerReplay;
