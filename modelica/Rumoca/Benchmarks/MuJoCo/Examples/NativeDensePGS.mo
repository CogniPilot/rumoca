// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model NativeDensePGS "Replay the native dense scalar PGS solver at a prepared state"
  function evaluate
    import Rumoca.Benchmarks.MuJoCo.Native.PGS;

    input Real projectedMetric[:, size(projectedMetric, 1)];
    input Real jacobian[size(projectedMetric, 1), :];
    input Real reference[size(jacobian, 1)], smoothResidual[size(jacobian, 1)];
    input Real inverseRegularization[size(jacobian, 1)], regularization[size(jacobian, 1)];
    input Real frictionLoss[size(jacobian, 1)];
    input Real mass[:], factor[size(mass, 1)], inverseDiagonal[size(jacobian, 2)];
    input Integer columns[size(mass, 1)], rowEnd[size(jacobian, 2)];
    input Real smoothAcceleration[size(jacobian, 2)], previousAcceleration[size(jacobian, 2)];
    input Real tolerance;
    input Integer activeRows, equalities, frictionRows, iterationLimit, sweepCapacity;
    input Boolean warmStart, momentum, usePreparedMetric;
    output Real initialForce[size(jacobian, 1)], force[size(jacobian, 1)];
    output Integer state[size(jacobian, 1)], iterations;
    output Real generalizedForce[size(jacobian, 2)], acceleration[size(jacobian, 2)], improvement;
    output Real metric[size(jacobian, 1), size(jacobian, 1)];
    output Real projectedRows[size(jacobian, 1), size(jacobian, 2)];
  algorithm
    if usePreparedMetric then
      metric := projectedMetric;
      projectedRows := zeros(size(jacobian, 1), size(jacobian, 2));
    else
      (metric, projectedRows) := PGS.projectMetric(factor, columns, rowEnd, jacobian, regularization, activeRows);
    end if;
    (initialForce, force, state, iterations, generalizedForce, acceleration, improvement) :=
      PGS.solvePrepared(metric, jacobian, reference, smoothResidual, inverseRegularization, regularization,
        frictionLoss, mass, factor, inverseDiagonal, columns, rowEnd, smoothAcceleration, previousAcceleration,
        tolerance, activeRows, equalities, frictionRows, iterationLimit, warmStart, momentum, sweepCapacity);
  end evaluate;

  parameter Integer coordinates(min = 1) = 21 annotation(Evaluate = true);
  parameter Integer packedEntries(min = 1) = 156 annotation(Evaluate = true);
  parameter Integer rows(min = 1) = 8 annotation(Evaluate = true);
  parameter Integer sweepCapacity(min = 1) = 100 annotation(Evaluate = true);
  parameter Boolean usePreparedMetric = false annotation(Evaluate = true);
  input Real projectedMetric[rows, rows], jacobian[rows, coordinates];
  input Real reference[rows], smoothResidual[rows], inverseRegularization[rows], regularization[rows], frictionLoss[rows];
  input Real mass[packedEntries], factor[packedEntries], inverseDiagonal[coordinates];
  input Integer columns[packedEntries](each start = 1), rowEnd[coordinates](each start = 1);
  input Real smoothAcceleration[coordinates], previousAcceleration[coordinates];
  input Real tolerance;
  input Integer activeRows(start = 0), equalities(start = 0), frictionRows(start = 0), iterationLimit(start = 24);
  input Boolean warmStart(start = true), momentum(start = true);
  output Real initialForce[rows], force[rows];
  output Integer state[rows], iterations;
  output Real generalizedForce[coordinates], acceleration[coordinates], improvement;
  output Real metric[rows, rows];
  output Real projectedRows[rows, coordinates];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (initialForce, force, state, iterations, generalizedForce, acceleration, improvement, metric, projectedRows) =
      evaluate(sample(projectedMetric), sample(jacobian), sample(reference), sample(smoothResidual),
        sample(inverseRegularization), sample(regularization), sample(frictionLoss), sample(mass), sample(factor),
        sample(inverseDiagonal), sample(columns), sample(rowEnd), sample(smoothAcceleration),
        sample(previousAcceleration), sample(tolerance), sample(activeRows), sample(equalities), sample(frictionRows),
        sample(iterationLimit), sweepCapacity, sample(warmStart), sample(momentum), usePreparedMetric);
  end when;

  annotation(Documentation(info = "<html>
<p>Supply the Jacobian and constraint data, and the packed inertia and
factor from the same reference state. Set <code>usePreparedMetric</code>
to supply <code>efc_AR</code> directly. The active prefix can contain
equalities, dry friction, and scalar unilateral rows. The replay publishes
the selected warm force, dual solution, and resulting joint acceleration.</p>
<p>Set <code>iterationLimit</code> to compare the result after a particular
PGS sweep. <code>momentum</code> is enabled by default as in MuJoCo 4.1.0.</p>
</html>"));
end NativeDensePGS;
