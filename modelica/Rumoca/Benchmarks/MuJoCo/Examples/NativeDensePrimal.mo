// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model NativeDensePrimal "Replay the native Newton or CG solver with prepared constraints"
  import Rumoca.Benchmarks.MuJoCo.Native.Primal;

  parameter Integer coordinates(min = 1) = 21 annotation(Evaluate = true);
  parameter Integer packedEntries(min = 1) = 156 annotation(Evaluate = true);
  parameter Integer rows(min = 1) = 16 annotation(Evaluate = true);
  parameter Integer sweepCapacity(min = 1) = 100 annotation(Evaluate = true);
  parameter Integer lineIterationLimit(min = 2) = 56 annotation(Evaluate = true);
  parameter Primal.Method solver = Primal.Method.Newton annotation(Evaluate = true);
  parameter Boolean elliptic = false "Include elliptic blocks in the active rows" annotation(Evaluate = true);
  input Real mass[packedEntries], factor[packedEntries], inverseDiagonal[coordinates];
  input Integer columns[packedEntries](each start = 1), rowEnd[coordinates](each start = 1);
  input Real jacobian[rows, coordinates];
  input Real smoothAcceleration[coordinates], smoothForce[coordinates], previousAcceleration[coordinates];
  input Real reference[rows], smoothResidual[rows], inverseRegularization[rows], regularization[rows], frictionLoss[rows];
  input Real tolerance, lineTolerance;
  input Integer activeRows(start = 0), equalities(start = 0), frictionRows(start = 0), iterationLimit(start = 24);
  input Boolean warmStart(start = true);
  input Integer coneWidth[rows](each start = 0) "Width at a normal row and zero elsewhere";
  input Real coneFriction[rows, 5](each start = 0), coneMu[rows](each start = 0);
  output Real acceleration[coordinates], force[rows], generalizedForce[coordinates];
  output Integer iterations, states[rows];
protected
  final parameter Boolean useNewton = solver == Primal.Method.Newton annotation(Evaluate = true);
  final parameter Integer coneRows = if elliptic then rows else 0 annotation(Evaluate = true);
  Clock tick = Clock(1, 1000);
initial equation
  assert(solver <> Primal.Method.ProjectedGaussSeidel, "Use NativeDensePGS to replay the dual solver");
equation
  when tick then
    (acceleration, force, generalizedForce, iterations, states) = Primal.solve(sample(mass), sample(columns),
      sample(rowEnd), sample(factor), sample(inverseDiagonal), sample(jacobian), sample(smoothAcceleration),
      sample(smoothForce), sample(previousAcceleration), sample(reference), sample(smoothResidual),
      sample(inverseRegularization), sample(regularization), sample(tolerance), sample(lineTolerance),
      sample(iterationLimit), lineIterationLimit, sample(warmStart), friction = zeros(max(1, rows - 1)), useNewton = useNewton,
      activeRows = sample(activeRows), equalities = sample(equalities), frictionRows = sample(frictionRows),
      frictionLoss = sample(frictionLoss), sweepCapacity = sweepCapacity, coneWidth = sample(coneWidth[1:coneRows]),
      blockFriction = sample(coneFriction), blockMu = sample(coneMu));
  end when;

  annotation(Documentation(info = "<html>
<p>Supply the prepared dense Jacobian and packed inertia with its factor
from the same reference state. The populated rows are ordered as equalities,
dry friction, then unilateral constraints or elliptic contact blocks. Set
<code>elliptic</code> and give each cone width, friction and slope at its
normal row. Set <code>solver</code>
to Newton or conjugate gradient and set <code>iterationLimit</code> at
run time to compare individual accepted iterations.</p>
</html>"));
end NativeDensePrimal;
