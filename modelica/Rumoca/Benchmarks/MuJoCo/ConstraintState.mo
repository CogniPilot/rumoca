// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo;
package ConstraintState "Constraint states recorded by both reference engines"
  constant Integer Satisfied = 0 "Satisfied unilateral row";
  constant Integer Quadratic = 1 "Quadratic cost region";
  constant Integer LinearNegative = 2 "Negative linear friction region";
  constant Integer LinearPositive = 3 "Positive linear friction region";
  constant Integer Cone = 4 "Elliptic friction cone surface region";

  annotation(Documentation(info = "<html>
<p>These integer values match <code>mjtConstraintState</code> in MuJoCo
and <code>ConstraintState</code> in MuJoCo Warp. Replay models expose the
codes directly for comparison with the reference traces.</p>
</html>"));
end ConstraintState;
