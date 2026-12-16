// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Warp;
package Cuda "Warp Newton benchmark with NVIDIA Binary32 arithmetic"
  extends DenseNewton(
    redeclare function solveHessian = Cuda.solveCudaHessian,
    redeclare function chooseStep = Cuda.chooseCudaStep);

protected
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

  package DeviceFactorization "Bind the Warp pivot operation"
    extends Cholesky(redeclare function inverseSquareRoot = Cuda.inverseSquareRoot);
  end DeviceFactorization;

  package DeviceLineSearch "Bind the approximate line-search operations"
    extends LineSearch(
      redeclare function divide = Cuda.divide,
      redeclare function squareRoot = Cuda.squareRoot,
      redeclare function subtractQuotient = Cuda.subtractQuotient);
  end DeviceLineSearch;

  function solveCudaHessian "Apply the device factorization and ordered substitutions"
    extends Cholesky.solveInterface;
  protected
    Real upper[size(A, 1), size(A, 1)];
  algorithm
    upper := DeviceFactorization.factor(A);
    x := DeviceFactorization.solveFactored(upper, b);
  end solveCudaHessian;

  function chooseCudaStep "Use the Warp line search with NVIDIA arithmetic"
    extends LineSearch.searchInterface;
  algorithm
    (alpha, improvement, exhausted) := DeviceLineSearch.search(massAcceleration, smoothForce,
      direction, massDirection, residual, rowDirection, inverseRegularization, activeRows,
      gradScale, decrement, directionSquared, inertiaScale, tolerance, lineTolerance, iterations);
  end chooseCudaStep;

  annotation(Documentation(info = "<html>
<p>Select this package for the NVIDIA CUDA comparison.
The target must select Binary32 call arithmetic and the
<code>nvptx-f32</code> device arithmetic profile. The external
declarations select checked arithmetic operations while the
Newton, factorization, and line-search algorithms are Modelica.</p>
</html>"));
end Cuda;
