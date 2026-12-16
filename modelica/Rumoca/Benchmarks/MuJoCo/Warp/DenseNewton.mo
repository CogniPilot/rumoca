// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
partial package DenseNewton "Dense Newton solver with a one-warp factor"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Rumoca.Benchmarks.MuJoCo.Warp.Reduction;

  replaceable partial function solveHessian
    extends Rumoca.Benchmarks.MuJoCo.Warp.Cholesky.solveInterface;
  end solveHessian;

  replaceable partial function chooseContactStep
    extends Rumoca.Benchmarks.MuJoCo.Warp.LineSearch.contactSearchInterface;
  end chooseContactStep;

  function solve "Compute acceleration and constraint forces from prepared dynamics"
    input Real mass[:];
    input Integer rowStart[:] "One-based starts of the mass product gathers, including the end";
    input Integer massEntry[:] "Packed mass index for each gather term";
    input Integer vectorColumn[size(massEntry, 1)] "Vector index for each gather term";
    input Integer massRow[size(mass, 1)] "Row of each packed lower-triangle entry";
    input Integer massColumn[size(mass, 1)] "Column of each packed lower-triangle entry";
    input Integer massDiagonal[size(rowStart, 1) - 1] "Packed diagonal entries in DOF order";
    input Real jacobian[:, :] "Dense Jacobian with the selected padded shape";
    input Real smoothAcceleration[size(massDiagonal, 1)];
    input Real smoothForce[size(massDiagonal, 1)];
    input Real previousAcceleration[size(massDiagonal, 1)];
    input Real reference[size(jacobian, 1)];
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer activeRows;
    input Integer rowTileWidth "Width of the constraint contraction tile";
    input Real tolerance;
    input Real lineTolerance;
    input Integer iterationLimit;
    input Integer lineIterationLimit;
    input Boolean warmStart = true;
    input Integer equalities = 0, frictionRows = 0;
    input Real frictionLoss[size(jacobian, 1)] = zeros(size(jacobian, 1));
    input Integer sweepCapacity = iterationLimit "Structural upper bound for the iteration limit";
    output Real acceleration[size(massDiagonal, 1)];
    output Real force[size(jacobian, 1)];
    output Real generalizedForce[size(massDiagonal, 1)];
    output Integer iterations;
    output Real massAcceleration[size(massDiagonal, 1)] "Inertia product carried by Newton and used by Euler";
  protected
    Integer n = size(massDiagonal, 1);
    Integer padded = size(jacobian, 2);
    Integer rows = size(jacobian, 1);
    Real ma[n];
    Real residual[rows];
    Integer state[rows];
    Integer previousState[rows];
    Integer changes[rows];
    Integer changedRows;
    Real H[padded, padded];
    Real inertia;
    Real gradient[n];
    Real gradientSquared;
    Real gradScale;
    Real direction[n];
    Real directionSquared;
    Real decrement;
    Real massDirection[n];
    Real rowDirection[rows];
    Real alpha;
    Real improvement;
    Boolean exhausted;
    Boolean refreshDirection;
    Boolean stateChanged;
  algorithm
    assert(n <= padded and padded <= Reduction.lanes, "The padded system must fit one warp");
    assert(activeRows >= 0 and activeRows <= rows and rowTileWidth > 0, "Invalid constraint tile");
    assert(iterationLimit >= 0 and iterationLimit <= sweepCapacity, "Newton iteration limit exceeds the sweep capacity");
    iterations := 0;
    force := zeros(rows);
    generalizedForce := zeros(n);
    acceleration := Arithmetic.initialAcceleration(smoothAcceleration, previousAcceleration, activeRows, warmStart, true);
    if activeRows == 0 or n == 0 then
      massAcceleration := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, acceleration);
      return;
    end if;

    ma := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, acceleration);
    residual := Arithmetic.jacobianResidual(jacobian, acceleration, reference, activeRows);
    (force, state) := Arithmetic.scalarConstraints(residual, inverseRegularization, frictionLoss, equalities,
      frictionRows, activeRows);
    (, gradient) := Arithmetic.gradient(jacobian, force, ma, smoothForce, activeRows);
    H := Arithmetic.hessian(mass, massRow, massColumn, jacobian, inverseRegularization, state, n, activeRows, rowTileWidth);
    inertia := Arithmetic.inertiaScale(mass, massDiagonal);
    gradientSquared := orderedSquaredNorm(gradient);
    (direction, directionSquared, decrement) := searchDirection(H, gradient);
    gradScale := 1;
    refreshDirection := true;
    massDirection := zeros(n);
    rowDirection := zeros(rows);

    for iteration in 1:sweepCapacity loop
      if iteration > iterationLimit then
        break;
      end if;
      if refreshDirection then
        massDirection := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, direction);
        rowDirection := Arithmetic.jacobianProduct(jacobian, direction, activeRows);
      end if;
      (alpha, improvement, exhausted) := chooseContactStep(ma, smoothForce, direction, massDirection,
        residual, rowDirection, inverseRegularization, activeRows, gradScale, decrement,
        directionSquared, inertia, tolerance, lineTolerance, lineIterationLimit, equalities = equalities,
        frictionRows = frictionRows, frictionLoss = frictionLoss);
      (acceleration, ma, residual) := Arithmetic.advance(acceleration, ma, residual,
        direction, massDirection, rowDirection, activeRows, alpha);
      previousState := state;
      (force, state) := Arithmetic.scalarConstraints(residual, inverseRegularization, frictionLoss, equalities,
        frictionRows, activeRows);
      (changes, changedRows, stateChanged) := changedConstraints(previousState, state, activeRows);
      refreshDirection := stateChanged or exhausted;
      if refreshDirection then
        H := Arithmetic.updateHessian(H, jacobian, inverseRegularization, state, changes, changedRows, n);
        (, gradient) := Arithmetic.gradient(jacobian, force, ma, smoothForce, activeRows);
        gradientSquared := orderedSquaredNorm(gradient);
        (direction, directionSquared, decrement) := searchDirection(H, gradient);
        gradScale := 1;
      else
        (gradScale, gradientSquared, decrement) := Arithmetic.rescaleGradient(gradScale, gradientSquared, decrement, alpha);
      end if;
      iterations := iteration;
      if Arithmetic.converged(inertia, gradientSquared, decrement, improvement, alpha, tolerance) then
        break;
      end if;
    end for;
    generalizedForce := Arithmetic.recoverForce(ma, smoothForce, gradient, gradScale, activeRows);
    massAcceleration := ma;
  end solve;

  function solveElliptic "Run the full-rebuild Newton solve for an elliptic constraint layout"
    input Real mass[:];
    input Integer rowStart[:] "One-based starts of the mass product gathers, including the end";
    input Integer massEntry[:] "Packed mass index for each gather term";
    input Integer vectorColumn[size(massEntry, 1)] "Vector index for each gather term";
    input Integer massRow[size(mass, 1)] "Row of each packed lower-triangle entry";
    input Integer massColumn[size(mass, 1)] "Column of each packed lower-triangle entry";
    input Integer massDiagonal[size(rowStart, 1) - 1] "Packed diagonal entries in DOF order";
    input Real jacobian[:, :] "Dense Jacobian with the selected padded shape";
    input Real smoothAcceleration[size(massDiagonal, 1)];
    input Real smoothForce[size(massDiagonal, 1)];
    input Real previousAcceleration[size(massDiagonal, 1)];
    input Real reference[size(jacobian, 1)];
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer activeRows;
    input Integer rowTileWidth "Width of the constraint contraction tile";
    input Real tolerance;
    input Real lineTolerance;
    input Integer iterationLimit;
    input Integer lineIterationLimit;
    input Boolean warmStart = true;
    input Integer coneWidth[size(jacobian, 1)] "Width at each cone's normal row, zero at other rows";
    input Real coneFriction[size(jacobian, 1), 5];
    input Real muScale = 1 "Reciprocal square root of the impedance ratio";
    input Integer sweepCapacity = iterationLimit "Structural upper bound for the iteration limit";
    input Integer equalities = 0, frictionRows = 0;
    input Real frictionLoss[size(jacobian, 1)] = zeros(size(jacobian, 1));
    output Real acceleration[size(massDiagonal, 1)];
    output Real force[size(jacobian, 1)];
    output Real generalizedForce[size(massDiagonal, 1)];
    output Integer iterations;
    output Real massAcceleration[size(massDiagonal, 1)] "Inertia product carried by Newton and used by Euler";
  protected
    Integer n = size(massDiagonal, 1);
    Integer rows = size(jacobian, 1);
    Integer layout[rows], state[rows];
    Real residual[rows], rowDirection[rows], coefficients[rows, 6], coneWeight[rows];
    Real H[size(jacobian, 2), size(jacobian, 2)];
    Real ma[n], gradient[n], direction[n], massDirection[n];
    Real inertia, gradientSquared, directionSquared, decrement, alpha, improvement;
  algorithm
    assert(n <= size(jacobian, 2) and size(jacobian, 2) <= Reduction.lanes, "The padded system must fit one warp");
    assert(activeRows >= 0 and activeRows <= rows and rowTileWidth > 0, "Invalid constraint tile");
    assert(iterationLimit >= 0 and iterationLimit <= sweepCapacity, "Newton iteration limit exceeds the sweep capacity");
    iterations := 0;
    force := zeros(rows);
    generalizedForce := zeros(n);
    acceleration := Arithmetic.initialAcceleration(smoothAcceleration, previousAcceleration, activeRows, warmStart, true);
    ma := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, acceleration);
    if activeRows == 0 or n == 0 then
      massAcceleration := ma;
      return;
    end if;

    layout := EllipticCone.checkedLayout(coneWidth, activeRows, equalities + frictionRows);
    residual := Arithmetic.jacobianResidual(jacobian, acceleration, reference, activeRows);
    (force, state, coefficients, coneWeight) :=
      Arithmetic.constraints(residual, inverseRegularization, activeRows, layout, coneFriction, muScale,
        equalities, frictionRows, frictionLoss);
    (generalizedForce, gradient) := Arithmetic.gradient(jacobian, force, ma, smoothForce, activeRows);
    H := coneHessian(mass, massRow, massColumn, jacobian, inverseRegularization, state,
      coefficients, coneWeight, layout, n, activeRows, rowTileWidth);
    (direction, directionSquared, decrement) := searchDirection(H, gradient);
    inertia := Arithmetic.inertiaScale(mass, massDiagonal);

    for iteration in 1:sweepCapacity loop
      if iteration > iterationLimit then
        break;
      end if;
      massDirection := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, direction);
      rowDirection := Arithmetic.jacobianProduct(jacobian, direction, activeRows);
      (alpha, improvement,) := chooseContactStep(ma, smoothForce, direction, massDirection, residual,
        rowDirection, inverseRegularization, activeRows, 1, decrement, directionSquared, inertia, tolerance,
        lineTolerance, lineIterationLimit, coneWidth = coneWidth, coneFriction = coneFriction, muScale = muScale,
        equalities = equalities, frictionRows = frictionRows, frictionLoss = frictionLoss);
      (acceleration, ma, residual) := Arithmetic.advance(acceleration, ma, residual,
        direction, massDirection, rowDirection, activeRows, alpha);
      (force, state, coefficients, coneWeight) :=
        Arithmetic.constraints(residual, inverseRegularization, activeRows, layout, coneFriction, muScale,
          equalities, frictionRows, frictionLoss);
      (generalizedForce, gradient) := Arithmetic.gradient(jacobian, force, ma, smoothForce, activeRows);
      H := coneHessian(mass, massRow, massColumn, jacobian, inverseRegularization, state,
        coefficients, coneWeight, layout, n, activeRows, rowTileWidth);
      (direction, directionSquared, decrement) := searchDirection(H, gradient);
      gradientSquared := orderedSquaredNorm(gradient);
      iterations := iteration;
      if Arithmetic.converged(inertia, gradientSquared, decrement, improvement, alpha, tolerance) then
        break;
      end if;
    end for;
    massAcceleration := ma;
  end solveElliptic;

protected
  function coneHessian "Rebuild the dense Hessian from the current elliptic curvature"
    input Real mass[:];
    input Integer massRow[size(mass, 1)], massColumn[size(mass, 1)];
    input Real jacobian[:, :], inverseRegularization[size(jacobian, 1)];
    input Integer state[size(jacobian, 1)];
    input Real coefficients[size(jacobian, 1), 6], coneWeight[size(jacobian, 1)];
    input Integer layout[size(jacobian, 1)], activeAxes, activeRows, rowTileWidth;
    output Real H[size(jacobian, 2), size(jacobian, 2)];
  protected
    Real effectiveJacobian[size(jacobian, 1), size(jacobian, 2)], weights[size(jacobian, 1)];
  algorithm
    (effectiveJacobian, weights) :=
      EllipticCone.applyRows(jacobian, inverseRegularization, state, coefficients, coneWeight, layout, activeRows);
    H := Arithmetic.weightedHessian(mass, massRow, massColumn, effectiveJacobian, weights, activeAxes, activeRows, rowTileWidth);
  end coneHessian;

public
  function searchDirection "Solve for the Newton direction and use the Warp tile reduction"
    input Real H[:, size(H, 1)];
    input Real gradient[:];
    output Real direction[size(gradient, 1)];
    output Real directionSquared;
    output Real decrement;
  protected
    Integer padded = size(H, 1);
    Real rhs[padded];
    Real solution[padded];
    Real terms[Reduction.lanes, 2];
    Real sums[2];
  algorithm
    rhs := zeros(padded);
    for axis in 1:size(gradient, 1) loop
      rhs[axis] := gradient[axis];
    end for;
    solution := solveHessian(H, rhs);
    terms := zeros(Reduction.lanes, 2);
    for axis in 1:padded loop
      terms[axis, 1] := solution[axis]*solution[axis];
      terms[axis, 2] := rhs[axis]*solution[axis];
    end for;
    sums := Reduction.sumLanes(terms, padded);
    directionSquared := sums[1];
    decrement := sums[2];
    for axis in 1:size(gradient, 1) loop
      direction[axis] := -solution[axis];
    end for;
  end searchDirection;

protected
  function changedConstraints "Record changes of quadratic membership and any state change"
    input Integer previousState[:];
    input Integer nextState[size(previousState, 1)];
    input Integer activeRows;
    output Integer changes[size(previousState, 1)];
    output Integer count;
    output Boolean stateChanged;
  algorithm
    changes := fill(0, size(previousState, 1));
    count := 0;
    stateChanged := false;
    for row in 1:size(previousState, 1) loop
      if row > activeRows then
        break;
      end if;
      stateChanged := stateChanged or previousState[row] <> nextState[row];
      if (previousState[row] == ConstraintState.Quadratic) <> (nextState[row] == ConstraintState.Quadratic) then
        count := count + 1;
        changes[count] := row;
      end if;
    end for;
  end changedConstraints;

  function orderedSquaredNorm "Sum rounded squares in ascending DOF order"
    input Real value[:];
    output Real squared;
  algorithm
    squared := 0;
    for axis in 1:size(value, 1) loop
      squared := squared + value[axis]*value[axis];
    end for;
  end orderedSquaredNorm;

  annotation(Documentation(info = "<html>
<p>Solves prepared dense equality, dry-friction, and contact rows using
the Warp Newton iteration. Supply the mass, Jacobian, references, and
smooth dynamics for a padded system that fits one warp. For pyramidal
contacts, the stored direction and its two matrix products are reused
until a constraint changes state or the line search exhausts the ray's
precision. Only changes in quadratic membership update the Hessian.</p>
<p>The concrete package selects the factor and line-search arithmetic.
Constraint-state updates and the gradient norm use ascending index order.
Bitwise comparison with a parallel execution requires matching its
reduction and change-recording order.</p>
</html>"));
end DenseNewton;
