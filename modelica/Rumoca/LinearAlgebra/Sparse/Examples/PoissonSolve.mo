// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Examples;
model PoissonSolve "Solve a 3x3-grid Poisson problem with the sparse LDL' factorization"
  parameter Integer n = 9 "Unknowns, one per interior grid point";
  parameter Integer colPtr[n + 1] = {1, 4, 7, 9, 12, 15, 17, 19, 21, 22}
    "Lower triangle of the five-point Laplacian, natural ordering";
  parameter Integer rowIdx[21] = {1, 2, 4, 2, 3, 5, 3, 6, 4, 5, 7, 5, 6, 8, 6, 9, 7, 8, 8, 9, 9};
  parameter Real values[21] = {4, -1, -1, 4, -1, -1, 4, -1, 4, -1, -1, 4, -1, -1, 4, -1, 4, -1, 4, -1, 4};
  parameter Integer lnz = 29 "Cholesky.nonzeroCount(colPtr, rowIdx)";
  parameter Integer nOps = 66 "Cholesky.operationCount(colPtr, rowIdx)";
  Integer lColPtr[n + 1];
  Integer lRowIdx[lnz];
  Integer aSlot[21];
  Integer schedule[nOps, 4];
  Boolean valid "Pattern and sizes consistent";
  Real factorValues[lnz];
  Boolean ok "Factorization succeeded";
  Integer regularized;
  Real b[n] "Source term, growing with time";
  Real x[n] "Solution";
  Real residual "Largest |A*x - b|";
equation
  (lColPtr, lRowIdx, aSlot, schedule, valid) = Cholesky.analyze(colPtr, rowIdx, lnz, nOps);
  (factorValues, ok, regularized) = Cholesky.factor(n, lnz, aSlot, schedule, values);
  b = fill(1.0 + time, n);
  x = Cholesky.solve(lColPtr, lRowIdx, factorValues, b);
  residual = max(abs(Sparse.symmetricMulVec(colPtr, rowIdx, values, x) - b));
  annotation(experiment(StopTime = 1), Documentation(info = "<html>
<p>The discrete Laplacian of a 3x3 grid of interior points is a 9x9
symmetric positive-definite matrix with 21 stored entries in its lower
triangle. The sizes of its factor (29 entries, 10 of them fill) and of the
elimination schedule (66 steps) are stated as parameters; they are what
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.nonzeroCount\">nonzeroCount</a>
and <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.operationCount\">operationCount</a>
return for this pattern, and <code>valid</code> confirms it. Each step
factors the matrix and solves for a source term that grows with time;
<code>residual</code> stays at rounding level. The analysis does not depend
on time; it is written as an equation here only to keep the example short.</p>
</html>"));
end PoissonSolve;
