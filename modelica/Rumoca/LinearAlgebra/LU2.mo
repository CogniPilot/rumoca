// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package LU2 "Partial pivoting for repeated solves of a two by two system"

  function factor "Form the pivoted factors without computing a determinant"
    input Real A[2,2];
    output Real F[5] "U11, U12, L21, U22 and P12 for P A = L U";
  protected
    Boolean swap = abs(A[2,1]) > abs(A[1,1]);
    Real pivot = if swap then A[2,1] else A[1,1];
    Real upper = if swap then A[2,2] else A[1,2];
    Real lower = if swap then A[1,1] else A[2,1];
    Real last = if swap then A[1,2] else A[2,2];
    Real multiplier = if pivot == 0 then 0.0 else lower / pivot;
  algorithm
    F := {pivot, upper, multiplier, last - multiplier * upper, if swap then 1.0 else 0.0};
  end factor;

  function nonsingular "Both pivots must be nonzero before substitution"
    input Real F[5];
    output Boolean accepted;
  algorithm
    accepted := abs(F[1]) > 0 and abs(F[4]) > 0;
  end nonsingular;

  function solve "Apply the permutation and substitute with nonsingular factors"
    input Real F[5];
    input Real b[2];
    output Real x[2];
  protected
    Real first = if F[5] == 0 then b[1] else b[2];
    Real last = if F[5] == 0 then b[2] else b[1];
  algorithm
    x[2] := (last - F[3] * first) / F[4];
    x[1] := (first - F[2] * x[2]) / F[1];
  end solve;
  annotation(Documentation(info="<html>
<p>For several right-hand sides with one 2 by 2 matrix, call
<a href=\"modelica://Rumoca.LinearAlgebra.LU2.factor\">factor</a> once and check
<a href=\"modelica://Rumoca.LinearAlgebra.LU2.nonsingular\">nonsingular</a> before
calling <a href=\"modelica://Rumoca.LinearAlgebra.LU2.solve\">solve</a>. Keep all five
entries of the factor, including the final row exchange flag.</p>
</html>"));
end LU2;
