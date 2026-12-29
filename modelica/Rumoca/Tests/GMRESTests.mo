// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model GMRESTests "Two Arnoldi steps and true-residual confirmation without a stored operator"
  function solve
    import G = Rumoca.LinearAlgebra.GMRES;
    input Real scale;
    output Boolean ok;
  protected
    Real basis[2,2], first[2,1], direction[2], column[3], upper[3,2];
    Real rotations[2,3], rhs[3], x[2], coefficients[2], check[2];
    Real tolerance, beta, reference, relative;
    Integer restart, cycles;
    Boolean valid, complete;
  algorithm
    (tolerance,restart,cycles) := G.defaults();
    (reference,valid) := G.length({1,0});
    ok := valid and restart >= 2 and cycles > 0;
    (direction,beta,relative,complete,valid) := G.residual({1,0},{0,0},reference,tolerance,false);
    ok := ok and valid and not complete and relative == 1;
    first[:,1] := direction;
    basis[:,1] := direction;
    (direction,rotations,rhs,column,complete,valid) := G.arnoldi(first,{3*scale,4*scale},
      zeros(2,3),{beta,0,0},reference,tolerance);
    ok := ok and valid and not complete and abs(direction[2]-1) < 1e-12;
    basis[:,2] := direction;
    upper[:,1] := column;
    (direction,rotations,rhs,column,complete,valid) := G.arnoldi(basis,{scale,2*scale},
      rotations,rhs,reference,tolerance);
    ok := ok and valid and complete;
    upper[:,2] := column;
    (x,coefficients,valid) := G.correct(basis,rhs,upper,{0,0});
    ok := ok and valid and abs(scale*x[1]-1) < 1e-12 and abs(scale*x[2]+2) < 1e-12;
    (check,beta,relative,complete,valid) := G.residual({1,0},
      {scale*(3*x[1]+x[2]),scale*(4*x[1]+2*x[2])},reference,tolerance,false);
    ok := ok and valid and complete and relative <= tolerance;
    upper[2,2] := 0;
    (x,coefficients,valid) := G.correct(basis,rhs,upper,{1,2});
    ok := ok and not valid and x[1] == 1 and x[2] == 2;
  end solve;
  Boolean regular = solve(1);
  Boolean small = solve(1e-20);
equation
  assert(regular and small, "Rotate the Hessenberg columns and check the solution against the operator");
end GMRESTests;
