// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Cholesky;
function solve "Solve A*x = b with an LDL' factorization"
  input Integer lColPtr[:] "Column starts of L";
  input Integer lRowIdx[:] "Row of each stored entry of L";
  input Real factorValues[size(lRowIdx, 1)] "Factorization from factor";
  input Real b[size(lColPtr, 1) - 1] "Right-hand side";
  output Real x[size(lColPtr, 1) - 1] "Solution";
protected
  Integer n = size(lColPtr, 1) - 1;
  Integer lnz = size(lRowIdx, 1);
  Integer column[size(lRowIdx, 1)] = Sparse.entryColumns(lColPtr, size(lRowIdx, 1));
  Integer i;
  Integer j;
algorithm
  x := b;
  // L y = b: column j is final once every earlier column has been applied.
  for p in 1:lnz loop
    i := lRowIdx[p];
    j := column[p];
    if i <> j and i >= 1 and i <= n and j >= 1 and j <= n then
      x[i] := x[i] - factorValues[p] * x[j];
    end if;
  end for;
  for p in 1:lnz loop
    i := lRowIdx[p];
    j := column[p];
    if i == j and j >= 1 and j <= n then
      x[j] := x[j] / factorValues[p];
    end if;
  end for;
  // transpose(L) x = z: visiting the entries backwards finishes the later
  // columns first.
  for p in lnz:-1:1 loop
    i := lRowIdx[p];
    j := column[p];
    if i <> j and i >= 1 and i <= n and j >= 1 and j <= n then
      x[j] := x[j] - factorValues[p] * x[i];
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Forward substitution with the unit lower factor, division by the
diagonal <code>D</code>, and backward substitution with its transpose, each
one pass over the stored entries of <code>L</code>
(<code>3*lnz</code> steps in all). Pass the pattern from
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.analyze\">analyze</a>
and the values from
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.factor\">factor</a>;
use the result only when the factorization reported <code>ok</code>.</p>
</html>"));
end solve;
