// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpSparseNewtonHessianCuda "Replay one deterministic sparse Newton matrix and search direction"
  import Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
  import Rumoca.Benchmarks.MuJoCo.Warp.SparseHessian;

  function replay "Assemble and optionally factor the prepared matrix"
    input Real inertia[:, size(inertia, 1)], jacobian[:];
    input Integer columns[size(jacobian, 1)], rowAddress[:], rowWidth[size(rowAddress, 1)];
    input Integer groupFirst[:], groupRows[size(groupFirst, 1)], activeRows, activeGroups;
    input Integer dofFrictionRow[size(inertia, 1)];
    input Real inverseRegularization[size(rowAddress, 1)], residual[size(rowAddress, 1)];
    input Integer state[size(rowAddress, 1)];
    input Real coneFriction[size(groupFirst, 1), 5], muScale, gradient[:];
    input Boolean factor;
    output Real hessian[size(inertia, 1), size(inertia, 1)];
    output Real direction[size(gradient, 1)], directionSquared, decrement;
  algorithm
    hessian := SparseHessian.assemble(inertia, jacobian, columns, rowAddress, rowWidth, groupFirst, groupRows,
      activeRows, activeGroups, size(gradient, 1), dofFrictionRow, inverseRegularization, residual, state,
      coneFriction, muScale);
    if factor then
      (direction, directionSquared, decrement) := Cuda.searchDirection(hessian, gradient);
    else
      direction := zeros(size(gradient, 1));
      directionSquared := 0;
      decrement := 0;
    end if;
  end replay;

  parameter Integer coordinates(min = 1, max = 32) = 21 annotation(Evaluate = true);
  parameter Integer paddedCoordinates(min = coordinates, max = 32) = 24 annotation(Evaluate = true);
  parameter Integer rows(min = 1) = 16 annotation(Evaluate = true);
  parameter Integer groups(min = 1) = rows annotation(Evaluate = true);
  parameter Integer entries(min = 1) = 181 annotation(Evaluate = true);
  input Real inertia[paddedCoordinates, paddedCoordinates](each start = 0), jacobian[entries](each start = 0);
  input Integer columns[entries](each start = 1), rowAddress[rows](each start = 1), rowWidth[rows](each start = 0);
  input Integer groupFirst[groups](each start = 1), groupRows[groups](each start = 0);
  input Integer activeRows(start = 0), activeGroups(start = 0), dofFrictionRow[paddedCoordinates](each start = 0);
  input Real inverseRegularization[rows](each start = 0), residual[rows](each start = 0);
  input Integer state[rows](each start = 0);
  input Real coneFriction[groups, 5](each start = 0), muScale(start = 1);
  input Real gradient[coordinates](each start = 0);
  input Boolean factor(start = false) "Compute the Newton direction as well as the assembled matrix";
  output Real hessian[paddedCoordinates, paddedCoordinates];
  output Real direction[coordinates], directionSquared, decrement;
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (hessian, direction, directionSquared, decrement) = replay(sample(inertia), sample(jacobian), sample(columns),
      sample(rowAddress), sample(rowWidth), sample(groupFirst), sample(groupRows), sample(activeRows), sample(activeGroups),
      sample(dofFrictionRow), sample(inverseRegularization), sample(residual), sample(state), sample(coneFriction),
      sample(muScale), sample(gradient), sample(factor));
  end when;

  annotation(Documentation(info = "<html>
<p>Supply the initial padded upper inertia, the packed constraint rows,
and the sparse group layout from the reference solver. Set
<code>factor = true</code> and supply the gradient to compare the
search direction and its two reductions.</p>
</html>"));
end WarpSparseNewtonHessianCuda;
