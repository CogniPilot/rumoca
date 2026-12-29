// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model AffineEliminationTests "Sparse substitution through a reduced affine system"
  function check
    import A = Rumoca.LinearAlgebra.Sparse.Affine;
    input Real a;
    output Boolean ok;
  protected
    Integer causal[2,2] = [2,1; 2,1], tears[2,1] = [3; 3];
    Integer ranges[3,3] = [1,4,6; 3,5,8; 1,4,0], index[8] = {1,2,3,2,3,1,2,3};
    Integer bounds[2,3] = [3,2,1; 3,2,1];
    Real values[8] = {4,2,3,a,1,1,-2,2};
    Real particular[3], reduced[1], solution[1], delta[3], diagonal;
    Real weights[3] = {1,0,0}, buffer[1], matrix[1,1];
    Boolean accepted, valid, usable, changed;
  algorithm
    (diagonal,valid,usable) := A.pivot({a,1},1);
    ok := valid and usable and diagonal == a;
    (diagonal,valid,usable) := A.pivot({1,1e-10},2);
    ok := ok and valid and not usable;
    // The second equation fixes x2 first. Eliminating x2 and x1
    // leaves 2.5*x3 = 7.5 in the third equation.
    (buffer,weights,accepted,changed) := A.response(2,a,{2,3},{a,1.0},bounds,{1,1,1},weights,tears);
    ok := ok and accepted and changed and weights[2] == -0.5;
    (buffer,weights,accepted,changed) := A.response(1,4,{1,2,3},{4.0,2.0,3.0},bounds,{1,1,1},weights,tears);
    ok := ok and accepted and changed and weights[3] == -0.5;
    (matrix,accepted) := A.schur(tears,ranges,index,values,bounds,{1,1,1},weights);
    ok := ok and accepted and matrix[1,1] == 2.5;
    (particular,reduced) := A.reduce(causal,tears,ranges,index,values,{-34.0,-7.0,-3.0},true,{2.0,1.0,1.0});
    solution := {reduced[1]/matrix[1,1]};
    (delta,accepted) := A.recover(causal,tears,bounds,{1,1,1},weights,solution,particular,true,{1.0,2.0,3.0});
    ok := ok and accepted and reduced[1] == 7.5 and max(abs(delta-{1,4,9})) < 1e-12;
  end check;

  function twoTears "Tears in reverse column order, shared support and an independent row"
    import A = Rumoca.LinearAlgebra.Sparse.Affine;
    input Real a;
    output Boolean ok;
  protected
    Integer causal[2,3] = [2,4,1; 2,4,1], tears[2,2] = [5,3; 5,3];
    Integer ranges[3,5] = [1,6,9,11,12; 5,8,10,11,13; 1,6,0,11,0];
    Integer index[13] = {1,2,3,4,5, 2,3,5, 1,3, 4, 2,5};
    Real values[13] = {1,2,3,4,5, a,4,-2, 1,1, 2, 1,1};
    Integer bounds[2,5] = [5,3,2,5,1; 6,4,2,4,1], column[6] = {1,2,1,2,1,2};
    Real weights[6] = {1,1,0,0,0,0}, buffer[2], matrix[2,2];
    Real particular[5], reduced[2], x[5];
    Real scales[5] = {1,2,3,4,5};
    Boolean accepted, changed;
  algorithm
    // x2 = 3 + x5 - 2*x3, x4 = 4 and x1 = 33 - 7*x5 + x3.
    (buffer,weights,accepted,changed) :=
      A.response(2,a,{2,3,5},{a,4.0,-2.0},bounds,column,weights,tears);
    ok := accepted and changed and weights[3] == 1 and weights[4] == -2;
    (buffer,weights,accepted,changed) :=
      A.response(4,2,{4},{2.0},bounds,column,weights,tears);
    ok := ok and accepted and not changed and max(abs(buffer)) == 0;
    for pass in 1:2 loop
      (buffer,weights,accepted,changed) :=
        A.response(1,1,{1,2,3,4,5},{1.0,2.0,3.0,4.0,5.0},bounds,column,weights,tears);
      ok := ok and accepted and changed == (pass == 1);
    end for;
    (matrix,accepted) := A.schur(tears,ranges,index,values,bounds,column,weights);
    ok := ok and accepted and max(abs(matrix-[2.0,-2.0; -7.0,2.0])) == 0;
    (particular,reduced) := A.reduce(causal,tears,ranges,index,values,{55.0,6.0,4.0,8.0,7.0},false,scales);
    ok := ok and max(abs(reduced-{4.0,-29.0})) == 0;
    (x,accepted) := A.recover(causal,tears,bounds,column,weights,{5.0,3.0},particular,false,scales);
    ok := ok and accepted and max(abs(x-{1.0,2.0,3.0,4.0,5.0})) == 0;
  end twoTears;

  function splitRow "Visit both sides of the diagonal in the original column order"
    import A = Rumoca.LinearAlgebra.Sparse.Affine;
    input Real a;
    output Boolean ok;
  protected
    Integer causal[2,4] = [1,2,4,3; 1,2,4,3], tears[2,1] = [5; 5];
    Integer ranges[3,5] = [1,2,3,7,9; 1,2,6,8,9; 1,2,5,8,0];
    Integer index[9] = {1,2, 1,2,3,4, 1,4, 5};
    Real values[9] = {a,a, 1e20,-1e20,2,-2, 1,1, 1};
    Real x[5], reduced[1];
  algorithm
    // Row 4 ends in its pivot. In row 3 the two large terms cancel
    // before x4 contributes. Subtracting the suffix first would lose it.
    (x,reduced) := A.reduce(causal,tears,ranges,index,values,
      {a,a,1.0,2.0,7.0},false,fill(1.0,5));
    ok := max(abs(x-{1.0,1.0,1.0,1.0,0.0})) == 0 and reduced[1] == 7;
  end splitRow;

  function mixedSupport "Full and gapped supports must use the same summation order"
    import A = Rumoca.LinearAlgebra.Sparse.Affine;
    input Real unit;
    output Boolean ok;
  protected
    Integer causal[2,2] = [1,2; 1,2], tears[2,5] = [3,4,5,6,7; 3,4,5,6,7];
    Integer bounds[2,7] = [6,11,1,2,3,4,5; 10,14,1,2,3,4,5];
    Integer column[14] = {1,2,3,4,5, 1,2,3,4,5, 1,2,4,5};
    Real weights[14] = {1,1,1,1,1, 1e20,1,0,-1e20,1, 1e20,1,-1e20,1};
    Real direction[5] = {unit,unit,unit,unit,unit};
    Real x[7];
    Boolean accepted;
  algorithm
    // A pairwise reduction would lose the last term as well as the first unit.
    (x,accepted) := A.recover(causal,tears,bounds,column,weights,direction,
      fill(0.0,7),false,fill(1.0,7));
    ok := accepted and max(abs(x-fill(unit,7))) == 0;
  end mixedSupport;

  parameter Real diagonal = 2.0;
  Boolean correct = check(diagonal);
  Boolean multiple = twoTears(diagonal);
  Boolean split = splitRow(diagonal);
  Boolean ordered = mixedSupport(1.0);
equation
  assert(correct, "Affine recovery, pivot guard and scaling");
  assert(multiple, "Schur complement with a shared and an empty support");
  assert(split, "Causal row pivot and ordered substitution");
  assert(ordered, "Preserve the order of sparse and contiguous updates");
end AffineEliminationTests;
