// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
partial package DenseNewton "Dense unilateral Newton solver with a one-warp factor"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Rumoca.Benchmarks.MuJoCo.Warp.Reduction;

  replaceable partial function solveHessian
    extends Rumoca.Benchmarks.MuJoCo.Warp.Cholesky.solveInterface;
  end solveHessian;

  replaceable partial function chooseStep
    extends Rumoca.Benchmarks.MuJoCo.Warp.LineSearch.searchInterface;
  end chooseStep;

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
  algorithm
    assert(n <= padded and padded <= Reduction.lanes, "The padded system must fit one warp");
    assert(activeRows >= 0 and activeRows <= rows and rowTileWidth > 0, "Invalid constraint tile");
    iterations := 0;
    force := zeros(rows);
    generalizedForce := zeros(n);
    acceleration := Arithmetic.initialAcceleration(smoothAcceleration, previousAcceleration, activeRows, warmStart, true);
    if activeRows == 0 or n == 0 then
      massAcceleration := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, acceleration);
      return;
    end if;

    ma := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, acceleration);
    residual := Arithmetic.jacobianProduct(jacobian, acceleration, activeRows);
    for row in 1:rows loop
      if row > activeRows then
        break;
      end if;
      residual[row] := residual[row] - reference[row];
    end for;
    (force, state) := Arithmetic.scalarConstraints(residual, inverseRegularization, zeros(rows), 0, 0, activeRows);
    (, gradient) := Arithmetic.gradient(jacobian, force, ma, smoothForce, activeRows);
    H := Arithmetic.hessian(mass, massRow, massColumn, jacobian, inverseRegularization, state, n, activeRows, rowTileWidth);
    inertia := Arithmetic.inertiaScale(mass, massDiagonal);
    gradientSquared := orderedSquaredNorm(gradient);
    (direction, directionSquared, decrement) := searchDirection(H, gradient);
    gradScale := 1;
    refreshDirection := true;
    massDirection := zeros(n);
    rowDirection := zeros(rows);

    for iteration in 1:iterationLimit loop
      if refreshDirection then
        massDirection := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, direction);
        rowDirection := Arithmetic.jacobianProduct(jacobian, direction, activeRows);
      end if;
      (alpha, improvement, exhausted) := chooseStep(ma, smoothForce, direction, massDirection,
        residual, rowDirection, inverseRegularization, activeRows, gradScale, decrement,
        directionSquared, inertia, tolerance, lineTolerance, lineIterationLimit);
      (acceleration, ma, residual) := Arithmetic.advance(acceleration, ma, residual,
        direction, massDirection, rowDirection, activeRows, alpha);
      previousState := state;
      (force, state) := Arithmetic.scalarConstraints(residual, inverseRegularization, zeros(rows), 0, 0, activeRows);
      (changes, changedRows) := changedConstraints(previousState, state, activeRows);
      refreshDirection := changedRows > 0 or exhausted;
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

protected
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

  function changedConstraints "Record changes of unilateral state in row order"
    input Integer previousState[:];
    input Integer nextState[size(previousState, 1)];
    input Integer activeRows;
    output Integer changes[size(previousState, 1)];
    output Integer count;
  algorithm
    changes := fill(0, size(previousState, 1));
    count := 0;
    for row in 1:size(previousState, 1) loop
      if row > activeRows then
        break;
      end if;
      if previousState[row] <> nextState[row] then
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
<p>Solves the dense unilateral constraint problem using the Warp
Newton iteration, from prepared mass, Jacobian, references and smooth
dynamics. The padded system fits one warp and the constraint rows have
quadratic penalties only on negative residuals. With unchanged
constraint states, the stored direction and its two matrix products
are reused until a constraint changes or the line search exhausts the
ray's precision.</p>
<p>The concrete package selects the factor and line-search arithmetic.
Constraint-state updates and the gradient norm use ascending index order.
Bitwise comparison with a parallel execution requires matching its
reduction and change-recording order.</p>
</html>"));
end DenseNewton;
