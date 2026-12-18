// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Warp;
package FusedUpperCholesky "Upper Cholesky with fused product subtractions"
  extends UpperCholesky(redeclare function subtractProduct = fusedSubtractProduct);

protected
  function fusedSubtractProduct "Subtract a product with one rounding"
    input Real residual;
    input Real left;
    input Real right;
    output Real result;
  algorithm
    result := Rumoca.MathUtilities.fusedMultiplyAdd(-left, right, residual);
  end fusedSubtractProduct;

  annotation(Documentation(info = "<html>
<p>Uses the ordering and positive-definite input contract of
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.UpperCholesky\">UpperCholesky</a>.
Each product subtraction in the factorization and triangular substitutions
is rounded once using <code>Rumoca.MathUtilities.fusedMultiplyAdd</code>.</p>
</html>"));
end FusedUpperCholesky;
