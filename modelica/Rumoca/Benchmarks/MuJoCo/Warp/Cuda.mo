// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Warp;
package Cuda "Warp solver and Euler benchmark with NVIDIA Binary32 arithmetic"
  extends DenseNewton(
    redeclare function solveHessian = Cuda.solveCudaHessian,
    redeclare function chooseContactStep = Cuda.chooseCudaContactStep);

  type Method = enumeration(
      Newton "Dense Newton",
      ConjugateGradient "Dense preconditioned conjugate gradient")
    "Constraint solver for the Warp replay";

  package ConjugateGradient "Use the CUDA arithmetic for the dense CG benchmark"
    extends DenseConjugateGradient(
      redeclare function precondition = Cuda.solveCudaInertiaFactor,
      redeclare function chooseContactStep = Cuda.chooseCudaContactStep);
    annotation(Documentation(info="<html>
<p>This specialization of
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.DenseConjugateGradient\">DenseConjugateGradient</a>
uses the inertia factor for preconditioning and
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.Cuda.chooseCudaContactStep\">chooseCudaContactStep</a>
for contact step selection. Use it to compare the dense conjugate gradient replay with
the Newton variant under the same contact arithmetic.</p>
</html>"));
  end ConjugateGradient;

  package DeviceLineSearch "Bind the Warp line search to NVIDIA arithmetic"
    extends LineSearch(
      redeclare function divide = Cuda.divide,
      redeclare function squareRoot = Cuda.squareRoot,
      redeclare function subtractQuotient = Cuda.subtractQuotient);
    annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.Cuda.chooseCudaContactStep\">chooseCudaContactStep</a>
uses this specialization of
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.LineSearch\">LineSearch</a> for the
prepared contact layout. It changes division, square root and subtraction of a
quotient to reproduce the benchmark's arithmetic. A difference in trial step selection
can originate in these rounded operations.</p>
</html>"));
  end DeviceLineSearch;

  function smoothAcceleration "Solve an awake dense inertia block against smooth generalized force"
    input Real mass[:];
    input Integer massRow[size(mass, 1)];
    input Integer massColumn[size(mass, 1)];
    input Real smoothForce[:];
    output Real acceleration[size(smoothForce, 1)];
    output Real upper[size(smoothForce, 1), size(smoothForce, 1)] "Upper inertia factor";
  algorithm
    upper := DeviceFactorization.factor(RigidBody.upperInertia(mass, massRow, massColumn, size(smoothForce, 1)));
    acceleration := solveCudaInertiaFactor(upper, smoothForce);
  end smoothAcceleration;

  function euler "Advance an awake dense inertia block after the constraint solve"
    input Real position[:];
    input Real velocity[:];
    input Integer jointType[:];
    input Integer positionStart[size(jointType, 1)];
    input Integer velocityStart[size(jointType, 1)];
    input Real acceleration[size(velocity, 1)] "Final acceleration from the constraint solve";
    input Real massAcceleration[size(velocity, 1)] "Inertia product carried by the final iterate";
    input Real mass[:] "Packed symmetric inertia";
    input Integer massRow[size(mass, 1)];
    input Integer massColumn[size(mass, 1)];
    input Real dampingDerivative[size(velocity, 1)];
    input Real stepSize;
    input Boolean integrateDamping = true;
    output Real nextPosition[size(position, 1)];
    output Real nextVelocity[size(velocity, 1)];
    output Real stepAcceleration[size(velocity, 1)];
  protected
    Real upper[size(velocity, 1), size(velocity, 1)];
  algorithm
    if integrateDamping then
      upper := Integration.dampedInertia(mass, massRow, massColumn, dampingDerivative, stepSize);
      stepAcceleration := solveCudaHessian(upper, massAcceleration);
    else
      stepAcceleration := acceleration;
    end if;
    nextVelocity := Integration.advanceVelocity(velocity, stepAcceleration, stepSize);
    nextPosition := Integration.advancePosition(position, nextVelocity, jointType, positionStart, velocityStart, stepSize);
  end euler;

  pure function inverseSquareRoot "Approximate reciprocal square root of a Cholesky pivot"
    input Real pivot;
    output Real inverseRoot;
    external "C" inverseRoot = rumoca_ptx_rsqrt_approx_f32(pivot);
  end inverseSquareRoot;

  pure function squareRoot "Approximate square root with subnormal flushing"
    input Real radicand;
    output Real root;
    external "C" root = rumoca_ptx_sqrt_approx_ftz_f32(radicand);
  end squareRoot;

  pure function divide "Approximate division with subnormal flushing"
    input Real numerator;
    input Real denominator;
    output Real quotient;
    external "C" quotient = rumoca_ptx_div_approx_ftz_f32(numerator, denominator);
  end divide;

  pure function subtractQuotient "Contraction-enabled subtraction of an approximate quotient"
    input Real base;
    input Real numerator;
    input Real denominator;
    output Real difference;
    external "C" difference = rumoca_ptx_sub_div_approx_ftz_f32(base, numerator, denominator);
  end subtractQuotient;

protected
  package DeviceFactorization "Bind the Warp pivot operation"
    extends Cholesky(redeclare function inverseSquareRoot = Cuda.inverseSquareRoot);
  end DeviceFactorization;

public
  function solveCudaHessian "Apply the device factorization and ordered substitutions"
    extends Cholesky.solveInterface;
  protected
    Real upper[size(A, 1), size(A, 1)];
  algorithm
    upper := DeviceFactorization.factor(A);
    x := DeviceFactorization.solveFactored(upper, b);
  end solveCudaHessian;

  function solveCudaInertiaFactor "Apply the prepared upper inertia factor"
    extends Cholesky.solveInterface;
  algorithm
    x := DeviceFactorization.solveFactored(A, b);
  end solveCudaInertiaFactor;

  function chooseCudaContactStep "Use NVIDIA arithmetic and the prepared contact layout"
    extends LineSearch.contactSearchInterface;
  algorithm
    (alpha, improvement, exhausted) := DeviceLineSearch.search(massAcceleration, smoothForce,
      direction, massDirection, residual, rowDirection, inverseRegularization, activeRows,
      gradScale, decrement, directionSquared, inertiaScale, tolerance, lineTolerance, iterations, useNewton,
      coneWidth, coneFriction, muScale, equalities, frictionRows, frictionLoss);
  end chooseCudaContactStep;

  annotation(Documentation(info = "<html>
<p>Select this package for the NVIDIA CUDA comparison.
The target must select Binary32 call arithmetic and the
<code>nvptx-f32</code> device arithmetic profile. The external
declarations select checked arithmetic operations while the
Newton, conjugate-gradient, factorization, and line-search algorithms
are Modelica.</p>
<p><code>euler</code> advances the positions and velocities of an awake
model using one dense inertia block and the supplied damping derivatives.
The damped solve uses the inertia product returned by <code>solve</code>.</p>
</html>"));
end Cuda;
