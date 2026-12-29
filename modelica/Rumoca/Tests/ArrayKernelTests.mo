// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model ArrayKernelTests "Exercise dimension-generic linear algebra through its ordinary Modelica API"
  function checkPivotedLU
    import LU = Rumoca.LinearAlgebra.ColumnLU;
    input Real a;
    output Boolean ok;
  protected
    Real factors[3,3], singular[2,2];
    Integer pivots[3], unused[2];
    Boolean accepted, singularAccepted;
    Real x[3], y[3];
  algorithm
    (factors,pivots,accepted) := LU.factor([0,1,1; a,1,1; -a,3,4]);
    (singular,unused,singularAccepted) := LU.factor([1,2; 2,4]);
    ok := accepted and not singularAccepted and pivots[1] == 2 and pivots[2] == 3 and pivots[3] == 3;
    if ok then
      x := LU.solve(factors,pivots,{1,3,4});
      y := LU.solve(factors,pivots,{1,1,2});
      ok := max(abs(x-{1,-2,3})) < 1e-12 and max(abs(y-{0,2,-1})) < 1e-12;
    end if;
  end checkPivotedLU;

  parameter Real x = 2.0;
equation
  assert(checkPivotedLU(x), "Tied pivots, repeated right-hand sides and a singular matrix");
end ArrayKernelTests;
