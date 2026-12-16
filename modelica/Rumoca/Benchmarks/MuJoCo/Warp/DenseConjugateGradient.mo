// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
partial package DenseConjugateGradient "Dense conjugate gradient in MuJoCo Warp order"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Rumoca.Benchmarks.MuJoCo.Warp.Reduction;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  replaceable partial function precondition
    extends Cholesky.solveInterface;
  end precondition;

  replaceable partial function chooseStep
    extends LineSearch.searchInterface;
  end chooseStep;

  replaceable partial function chooseContactStep
    extends LineSearch.contactSearchInterface;
  end chooseContactStep;

  function solve "Solve the prepared constraint problem with a dense inertia factor"
    input Real mass[:];
    input Integer rowStart[:] "One-based starts of the mass product gathers, including the end";
    input Integer massEntry[:] "Packed mass index for each gather term";
    input Integer vectorColumn[size(massEntry, 1)] "Vector index for each gather term";
    input Integer massDiagonal[min(Reduction.lanes, size(rowStart, 1) - 1)]
      "Packed diagonal entries for the one-warp coordinate domain";
    input Real upper[size(massDiagonal, 1), size(massDiagonal, 1)] "Upper Cholesky factor of the inertia";
    input Real jacobian[:, size(massDiagonal, 1)];
    input Real smoothAcceleration[size(massDiagonal, 1)];
    input Real smoothForce[size(massDiagonal, 1)];
    input Real previousAcceleration[size(massDiagonal, 1)];
    input Real reference[size(jacobian, 1)];
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer activeRows(min = 0, max = size(jacobian, 1)) "Length of the active row prefix";
    input Real tolerance;
    input Real lineTolerance;
    input Integer iterationLimit;
    input Integer lineIterationLimit;
    input Boolean warmStart = true;
    input Integer coneWidth[:] = fill(0, 0) "Width at each cone's normal row, zero at other rows";
    input Real coneFriction[size(coneWidth, 1), 5] = zeros(size(coneWidth, 1), 5);
    input Real muScale = 1 "Reciprocal square root of the impedance ratio";
    input Integer sweepCapacity = iterationLimit "Structural upper bound for the iteration limit";
    output Real acceleration[size(massDiagonal, 1)];
    output Real force[size(jacobian, 1)];
    output Real generalizedForce[size(massDiagonal, 1)];
    output Integer iterations;
    output Real massAcceleration[size(massDiagonal, 1)];
  protected
    Integer n = size(massDiagonal, 1);
    Integer rows = size(jacobian, 1);
    Integer coneLayout[size(coneWidth, 1)];
    Real ma[n];
    Real residual[rows], rowDirection[rows];
    Real gradient[n], preconditioned[n], previousGradient[n], previousPreconditioned[n];
    Real direction[n], massDirection[n];
    Real inertia, directionSquared, decrement, alpha, improvement, sums[5], scaledImprovement;
    Boolean converged;
  algorithm
    assert(iterationLimit >= 0 and iterationLimit <= sweepCapacity, "CG iteration limit exceeds the sweep capacity");
    iterations := 0;
    force := zeros(rows);
    generalizedForce := zeros(n);
    acceleration := Arithmetic.initialAcceleration(smoothAcceleration, previousAcceleration, activeRows, warmStart, true);
    ma := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, acceleration);
    if activeRows == 0 or n == 0 then
      massAcceleration := ma;
      return;
    end if;

    if size(coneWidth, 1) == 0 then
      coneLayout := fill(0, 0);
    else
      assert(size(coneWidth, 1) == rows, "The cone layout must cover the constraint rows");
      coneLayout := EllipticCone.checkedLayout(coneWidth, activeRows);
    end if;
    residual := Arithmetic.jacobianResidual(jacobian, acceleration, reference, activeRows);
    (force,,,) := Arithmetic.constraints(residual, inverseRegularization, activeRows, coneLayout, coneFriction, muScale);
    (generalizedForce, gradient) := Arithmetic.gradient(jacobian, force, ma, smoothForce, activeRows);
    inertia := Arithmetic.inertiaScale(mass, massDiagonal);
    preconditioned := precondition(upper, gradient);
    direction := -preconditioned;
    directionSquared := dot(direction, direction);
    decrement := max(0, (0.5*inertia)*dot(gradient, preconditioned));
    converged := decrement < tolerance;

    for iteration in 1:sweepCapacity loop
      if converged or iteration > iterationLimit then
        break;
      end if;
      massDirection := Arithmetic.massProduct(mass, rowStart, massEntry, vectorColumn, direction);
      rowDirection := Arithmetic.jacobianProduct(jacobian, direction, activeRows);
      if size(coneWidth, 1) == 0 then
        (alpha, improvement,) := chooseStep(ma, smoothForce, direction, massDirection,
          residual, rowDirection, inverseRegularization, activeRows, 0, 0,
          directionSquared, inertia, tolerance, lineTolerance, lineIterationLimit, false);
      else
        (alpha, improvement,) := chooseContactStep(ma, smoothForce, direction, massDirection,
          residual, rowDirection, inverseRegularization, activeRows, 0, 0,
          directionSquared, inertia, tolerance, lineTolerance, lineIterationLimit, false, coneWidth, coneFriction, muScale);
      end if;
      (acceleration, ma, residual) := Arithmetic.advance(acceleration, ma, residual,
        direction, massDirection, rowDirection, activeRows, alpha);
      previousGradient := gradient;
      previousPreconditioned := preconditioned;
      (force,,,) := Arithmetic.constraints(residual, inverseRegularization, activeRows, coneLayout, coneFriction, muScale);
      (generalizedForce, gradient) := Arithmetic.gradient(jacobian, force, ma, smoothForce, activeRows);
      preconditioned := precondition(upper, gradient);
      sums := directionTerms(direction, gradient, preconditioned, previousGradient, previousPreconditioned);
      iterations := iteration;
      scaledImprovement := inertia*improvement;
      converged := alpha == 0 or (scaledImprovement > 0 and scaledImprovement < tolerance)
        or inertia*sqrt(sums[5]) < tolerance;
      if not converged and iteration < iterationLimit then
        direction := updateDirection(direction, preconditioned, sums);
        directionSquared := dot(direction, direction);
      end if;
    end for;
    massAcceleration := ma;
  end solve;

protected
  constant Real minimum = 1e-15 "MuJoCo Warp's cutoff for lost conjugacy";

  function dot "Reduce products in lane order"
    input Real x[:];
    input Real y[size(x, 1)];
    output Real value;
  protected
    Real lanes[Reduction.lanes, 1];
    Real sums[1];
  algorithm
    lanes := zeros(Reduction.lanes, 1);
    for axis in 1:size(x, 1) loop
      lanes[axis, 1] := x[axis]*y[axis];
    end for;
    sums := Reduction.sumLanes(lanes);
    value := sums[1];
  end dot;

  function directionTerms "Reduce the five Hager–Zhang terms"
    input Real direction[:];
    input Real gradient[size(direction, 1)], preconditioned[size(direction, 1)];
    input Real previousGradient[size(direction, 1)], previousPreconditioned[size(direction, 1)];
    output Real sums[5];
  protected
    Real lanes[Reduction.lanes, 5];
    Real difference, preconditionedDifference;
  algorithm
    lanes := zeros(Reduction.lanes, 5);
    for axis in 1:size(direction, 1) loop
      difference := gradient[axis] - previousGradient[axis];
      preconditionedDifference := preconditioned[axis] - previousPreconditioned[axis];
      lanes[axis, :] := {direction[axis]*difference, difference*preconditionedDifference,
        difference*preconditioned[axis], direction[axis]*gradient[axis], gradient[axis]*gradient[axis]};
    end for;
    sums := Reduction.sumLanes(lanes);
  end directionTerms;

  function updateDirection "Apply the nonnegative Hager–Zhang coefficient"
    input Real direction[:];
    input Real preconditioned[size(direction, 1)];
    input Real sums[5];
    output Real next[size(direction, 1)];
  protected
    Real inverse, beta;
  algorithm
    beta := 0;
    if sums[1] >= minimum then
      inverse := 1/sums[1];
      beta := max(0, fusedMultiplyAdd(-((2*sums[2])*inverse), sums[4], sums[3])*inverse);
    end if;
    for axis in 1:size(direction, 1) loop
      next[axis] := fusedMultiplyAdd(beta, direction[axis], -preconditioned[axis]);
    end for;
  end updateDirection;

  annotation(Documentation(info = "<html>
<p>Replays the dense, awake, non-discrete MuJoCo Warp 4.1.0 conjugate-gradient
solve for unilateral rows and elliptic contact blocks. The caller supplies the upper inertia factor.
The coordinates fit one warp, so all remaining lanes of the CUDA block
contribute zeros to the search reductions.</p>
</html>"));
end DenseConjugateGradient;
