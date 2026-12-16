// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model NativeEllipticContact "Replay native elliptic rows and primal solver arithmetic"
  function evaluate
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    import Rumoca.Benchmarks.MuJoCo.ConstraintState;
    import Rumoca.Benchmarks.MuJoCo.Native.BLAS;
    import Rumoca.Benchmarks.MuJoCo.Native.ContactRows;
    import Rumoca.Benchmarks.MuJoCo.Native.EllipticCone;

    input Integer dimension;
    input Real axes[21, 6], velocity[21], center[3], point[3], frame[3, 3];
    input Real distance, margin, rawFriction[5], solref[2], solimp[5], solrefFriction[2];
    input Real impedanceRatio, inverseWeight, stepSize;
    input Boolean referenceSafe;
    input Real residual[dimension], direction[dimension], alpha;
    output Real jacobian[dimension, 21], rowVelocity[dimension], referenceAcceleration[dimension];
    output Real inverseRegularization[dimension], regularization[dimension], mu;
    output Real force[dimension], generalizedForce[21], cost;
    output Integer state;
    output Real shiftedCost, slope, curvature;
    output Real factorRows[dimension - 1, dimension], projectedFactor[dimension - 1, 21];
    output Integer rank;
  protected
    Real friction[5];
    Real quadratic[3], normal, normalVelocity, magnitude, coefficient;
    Real tangent[dimension - 1], tangentVelocity[dimension - 1];
  algorithm
    (jacobian, rowVelocity, referenceAcceleration, inverseRegularization, regularization, friction, mu) :=
      ContactRows.assemble(axes, velocity, Layout.bodyAffects[1, :], Layout.bodyAffects[7, :],
        zeros(3), center, point, frame, distance, margin, rawFriction, solref, solimp, impedanceRatio,
        0, inverseWeight, stepSize, referenceSafe, dimension, true, solrefFriction);
    (force, state, cost) := EllipticCone.update(residual, inverseRegularization, friction[1:dimension - 1], mu);
    generalizedForce := BLAS.transposeMultiply(jacobian, force);
    if state == ConstraintState.Cone then
      (factorRows, rank) := EllipticCone.factor(residual, friction[1:dimension - 1], mu, inverseRegularization[1]);
    else
      factorRows := zeros(dimension - 1, dimension);
      rank := 0;
    end if;
    projectedFactor := EllipticCone.projectFactor(factorRows, rank, jacobian);
    (quadratic, normal, normalVelocity, magnitude, coefficient, tangent, tangentVelocity) :=
      EllipticCone.prepareDirection(residual, direction, inverseRegularization, friction[1:dimension - 1], mu);
    (shiftedCost, slope, curvature) := EllipticCone.evaluateDirection(alpha, quadratic, normal, normalVelocity,
      magnitude, coefficient, mu, tangent, tangentVelocity);
  end evaluate;

  parameter Integer dimension = 3 "Contact dimension of 3, 4, or 6" annotation(Evaluate = true);
  input Real axes[21, 6], velocity[21], center[3], point[3], frame[3, 3];
  input Real distance, margin, rawFriction[5], solref[2], solimp[5], solrefFriction[2];
  input Real impedanceRatio, inverseWeight, stepSize;
  input Boolean referenceSafe(start = true);
  input Real residual[dimension], direction[dimension], alpha;
  output Real jacobian[dimension, 21], rowVelocity[dimension], referenceAcceleration[dimension];
  output Real inverseRegularization[dimension], regularization[dimension], mu;
  output Real force[dimension], generalizedForce[21], cost;
  output Integer state;
  output Real shiftedCost, slope, curvature;
  output Real factorRows[dimension - 1, dimension], projectedFactor[dimension - 1, 21];
  output Integer rank;
protected
  Clock tick = Clock(1, 1000);
initial equation
  assert(dimension == 3 or dimension == 4 or dimension == 6, "Elliptic contact dimension must be 3, 4, or 6");
equation
  when tick then
    (jacobian, rowVelocity, referenceAcceleration, inverseRegularization, regularization, mu,
      force, generalizedForce, cost, state, shiftedCost, slope, curvature, factorRows, projectedFactor, rank) =
      evaluate(dimension, sample(axes), sample(velocity), sample(center), sample(point), sample(frame),
        sample(distance), sample(margin), sample(rawFriction), sample(solref), sample(solimp), sample(solrefFriction),
        sample(impedanceRatio), sample(inverseWeight), sample(stepSize), sample(referenceSafe),
        sample(residual), sample(direction), sample(alpha));
  end when;
end NativeEllipticContact;
