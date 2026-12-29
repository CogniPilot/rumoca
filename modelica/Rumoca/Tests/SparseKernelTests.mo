// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model SparseKernelTests "Compressed LU with fill, exact cancellation and two panels"
  function check
    import LU = Rumoca.LinearAlgebra.Sparse.LU;
    import P = Rumoca.LinearAlgebra.Sparse.LU.Panels;
    input Real x;
    output Boolean ok;
  protected
    Integer ptr[6] = {1,4,7,8,9,10};
    Integer index[9] = {1,2,5,1,2,5,3,4,1};
    Integer order[5] = {1,2,3,4,5};
    Real values[9] = {4,x,x,x,5,1,1,1,1};
    Integer pivots[5], first[6], lower[5], rows[12], shortRows[1];
    Real diagonal[5], entries[12], shortEntries[1], a[5], b[5];
    Boolean accepted, exhausted;
  algorithm
    // The edge to row five cancels in column two. Column one must still
    // supply the path to the only remaining pivot in the second panel.
    (pivots,diagonal,first,lower,rows,entries,accepted,exhausted) :=
       P.factor(ptr,index,values,order,zeros(12));
    ok := accepted and not exhausted and LU.shiftedEntry(true,0.5,x) == 0
       and LU.shiftedEntry(false,0.5,x) == -1;
    if ok then
      a := P.substitute(pivots,diagonal,first,lower,rows,entries,{11,12,3,4,4});
      b := P.substitute(pivots,diagonal,first,lower,rows,entries,{3,-3,0,2,1});
      ok := pivots[5] == 5 and max(abs(a-{1,2,3,4,3})) < 1e-12
         and max(abs(b-{1,-1,0,2,1})) < 1e-12;
    end if;
    (pivots,diagonal,first,lower,shortRows,shortEntries,accepted,exhausted) :=
       P.factor(ptr,index,values,order,zeros(1));
    ok := ok and not accepted and exhausted;
    values[9] := 0.0;
    (pivots,diagonal,first,lower,rows,entries,accepted,exhausted) :=
       P.factor(ptr,index,values,order,zeros(12));
    ok := ok and not accepted and not exhausted;
  end check;

  function checkResume "Keep the first panel and its pruned reach lists when the second needs space"
    import P = Rumoca.LinearAlgebra.Sparse.LU.Panels;
    input Real diagonalValue;
    output Boolean ok;
  protected
    Integer ptr[9] = {1,3,6,9,12,15,18,21,23};
    Integer index[22] = {1,2, 1,2,3, 2,3,4, 3,4,5, 4,5,6, 5,6,7, 6,7,8, 7,8};
    Real values[22] = {diagonalValue,-1, -1,4,-1, -1,4,-1, -1,4,-1,
                       -1,4,-1, -1,4,-1, -1,4,-1, -1,4};
    Integer order[8] = {1,2,3,4,5,6,7,8};
    Integer pivots[8], first[9], lower[8], position[8], reachEnd[8];
    Integer prefixRows[16], rows[24], retry;
    Real diagonal[8], prefix[16], entries[24], x[8];
    Boolean accepted;
  algorithm
    (pivots,diagonal,first,lower,prefixRows,prefix,position,reachEnd,accepted,retry) :=
       P.advance(ptr,index,values,order,zeros(16),fill(0,8),zeros(8),fill(1,9),
                 fill(1,8),fill(0,16),fill(0,8),fill(0,8),1,true);
    ok := not accepted and retry == 5 and first[5] == 8;
    if ok then
      rows := fill(0,24);
      entries := zeros(24);
      for i in 1:16 loop
        rows[i] := prefixRows[i];
        entries[i] := prefix[i];
      end for;
      (pivots,diagonal,first,lower,rows,entries,position,reachEnd,accepted,retry) :=
         P.advance(ptr,index,values,order,entries,pivots,diagonal,first,lower,
                   rows,position,reachEnd,retry,true);
      ok := accepted and retry == 0 and first[9] == 15;
      if ok then
        x := P.substitute(pivots,diagonal,first,lower,rows,entries,{3,2,2,2,2,2,2,3});
        ok := max(abs(x-ones(8))) < 1e-12;
      end if;
    end if;
  end checkResume;

  function checkBand "A permuted tridiagonal with consecutive row exchanges and upper fill"
    import B = Rumoca.LinearAlgebra.Sparse.LU.Banded;
    input Real scale;
    output Boolean ok;
  protected
    Integer order[5], slot[13], below, above, height, column, pivots[5];
    Real coefficients[13] = {1,scale,4,3,6,1,3,0,-1,4,-1,5,2};
    Real packed[4,5], band[4,5], a[5], b[5];
    Boolean accepted;
  algorithm
    (order,slot,below,above,height) := B.layout({1,4,7,9,11,14},
      {1,3,5,2,4,5,1,3,2,4,1,2,5},{3,1,5,2,4});
    ok := below == 1 and above == 1 and height == 4;
    packed := zeros(4,5);
    for p in 1:13 loop
      column := div(slot[p]-1,4)+1;
      packed[slot[p]-4*(column-1),column] := coefficients[p];
    end for;
    (band,pivots,accepted) := B.factor(packed,below,above);
    ok := ok and accepted and pivots[1] == 2 and pivots[2] == 3;
    if ok then
      (a,ok) := B.solve(band,below,pivots,order,{5,27,2,28,16});
      (b,accepted) := B.solve(band,below,pivots,order,{3,7,2,10,7});
      ok := ok and accepted and max(abs(a-{1,2,3,4,5})) < 1e-12 and max(abs(b-ones(5))) < 1e-12;
    end if;
    packed[4,1] := 0.0;
    (band,pivots,accepted) := B.factor(packed,below,above);
    ok := ok and not accepted;
  end checkBand;

  function checkTriangular "No numerical elimination on a permuted triangular system"
    import B = Rumoca.LinearAlgebra.Sparse.LU.Banded;
    input Real scale;
    output Boolean ok;
  protected
    Integer order[3], slot[5], below, above, height, pivots[3];
    Real band[2,3], solution[3];
    Boolean accepted;
  algorithm
    (order,slot,below,above,height) := B.layout({1,3,5,6},{1,2,2,3,3},{1,2,3});
    ok := below == 0 and above == 1 and height == 2
      and sum(abs(order-{3,2,1})) == 0 and sum(abs(slot-{6,5,4,3,2})) == 0;
    (band,pivots,accepted) := B.factor([0,scale,scale; 1,1,1],below,above);
    ok := ok and accepted;
    if ok then
      (solution,accepted) := B.solve(band,below,pivots,order,{1,scale,2});
      ok := accepted and max(abs(solution-{1,0,2})) < 1e-12;
    end if;
  end checkTriangular;

  function checkFold "A cyclic nearest-neighbor stencil and two storage limits"
    import B = Rumoca.LinearAlgebra.Sparse.LU.Banded;
    import O = Rumoca.LinearAlgebra.Sparse.Ordering;
    input Integer limit;
    output Boolean ok;
  protected
    Integer ptr[9] = {1,3,5,7,9,11,13,15,17};
    Integer rows[16] = {2,8,1,3,2,4,3,5,4,6,5,7,6,8,1,7};
    Integer order[8], planned[8], slots[16], below, above, height;
    Integer column, pivots[8];
    Real packed[7,8], solution[8];
    Real values[16] = {2,-1,-1,2,-1,2,-1,2,-1,2,-1,2,-1,2,2,-1};
    Boolean accepted;
  algorithm
    order := O.reduceProfile(ptr,rows,limit);
    (planned,slots,below,above,height) := B.layout(ptr,rows,order,limit);
    ok := below == 2 and above == 2 and height == 7
      and sum(abs(planned-{1,8,2,7,3,6,4,5})) == 0;
    if ok then
      packed := zeros(7,8);
      for p in 1:16 loop
        column := div(slots[p]-1,7)+1;
        packed[slots[p]-7*(column-1),column] := values[p];
      end for;
      (packed,pivots,accepted) := B.factor(packed,below,above);
      ok := accepted;
      if accepted then
        (solution,accepted) := B.solve(packed,below,pivots,planned,{14,-1,0,1,2,3,4,13});
        ok := accepted and max(abs(solution-{1,2,3,4,5,6,7,8})) < 1e-12;
      end if;
    end if;
    (planned,slots,below,above,height) := B.layout(ptr,rows,order,limit-1);
    ok := ok and height == 0 and sum(abs(planned-order)) == 0;
    // The folded ring has the same profile and strictly smaller bandwidth
    // even when the user has requested no packed band storage.
    planned := O.reduceProfile(ptr,rows);
    ok := ok and sum(abs(planned-order)) == 0;
  end checkFold;

  function checkOrdering "An isolated vertex, an asymmetric star and an optimal chain"
    import O = Rumoca.LinearAlgebra.Sparse.Ordering;
    input Integer leaf;
    output Boolean ok;
  protected
    Integer star[5], symmetric[5], repeated[5], chain[5], narrow[4];
  algorithm
    star := O.reduceProfile({1,5,7,8,10,10},{1,2,3,leaf,1,2,3,1,4});
    symmetric := O.reduceProfile({1,5,7,9,11,11},{1,2,3,leaf,1,2,1,3,1,4});
    repeated := O.reduceProfile({1,5,7,9,11,11},{1,2,3,leaf,1,2,1,1,1,4});
    chain := O.reduceProfile({1,2,3,4,5,5},{2,3,leaf,5});
    narrow := O.reduceProfile({1,3,6,9,11},{1,2,1,2,3,2,3,leaf,3,4});
    ok := sum(abs(star-{4,3,1,2,5})) == 0 and sum(abs(chain-{1,2,3,4,5})) == 0
      and sum(abs(symmetric-star)) == 0 and sum(abs(repeated-star)) == 0
      and sum(abs(narrow-{1,2,3,4})) == 0;
  end checkOrdering;

  function checkSupport "Stored zeros and reserved fill cannot justify pivots"
    import P = Rumoca.LinearAlgebra.Sparse.LU.Panels;
    import B = Rumoca.LinearAlgebra.Sparse.LU.Banded;
    input Real a;
    output Boolean ok;
  protected
    Integer ptr[4] = {1,4,6,7}, index[6] = {1,2,3,1,3,1}, order[3] = {1,2,3};
    Real values[6] = {5,3,1,1,0,3};
    Integer pivots[3], first[4], lower[3], rows[6];
    Real diagonal[3], entries[6], packed[7,3], factors[7,3];
    Boolean accepted, exhausted;
  algorithm
    (pivots,diagonal,first,lower,rows,entries,accepted,exhausted) :=
      P.factor(ptr,index,values,order,zeros(6));
    ok := not accepted and not exhausted;
    values[5] := a;
    (pivots,diagonal,first,lower,rows,entries,accepted,exhausted) :=
      P.factor(ptr,index,values,order,zeros(6));
    ok := ok and accepted and not exhausted;
    packed := zeros(7,3);
    packed[5,1] := 5;
    packed[6,1] := 3;
    packed[7,1] := 1;
    packed[4,2] := 1;
    packed[3,3] := 3;
    (factors,pivots,accepted) := B.factor(packed,2,2);
    ok := ok and not accepted;
    packed[6,2] := a;
    (factors,pivots,accepted) := B.factor(packed,2,2);
    ok := ok and accepted;
  end checkSupport;

  function checkTridiagonal "Apply the same accepted factor through both substitution algorithms"
    import B = Rumoca.LinearAlgebra.Sparse.LU.Banded;
    input Real diagonal;
    output Boolean ok;
  protected
    Integer pivots[4];
    Real band[4,4], solution[4], reference[4];
    Boolean accepted, solved;
  algorithm
    (band,pivots,accepted) := B.factor(
      [0,0,0,0; 0,-1,-1,-1; diagonal,diagonal,diagonal,diagonal; -1,-1,-1,0],1,1);
    ok := accepted and max(abs(pivots-{1,2,3,4})) == 0;
    if ok then
      (solution,solved) := B.solveTridiagonal(band,{0,0,0,5});
      (reference,accepted) := B.solve(band,1,pivots,{1,2,3,4},{0,0,0,5});
      ok := solved and accepted and max(abs(reference-solution)) == 0
        and max(abs(solution-{1,2,3,4})) < 1e-12;
    end if;
  end checkTridiagonal;

  parameter Real x = 2.0;
  Boolean directOK = checkTridiagonal(x);
  Boolean sparseOK = check(x);
  Boolean resumeOK = checkResume(2*x);
  Boolean bandOK = checkBand(x);
  Boolean triangularOK = checkTriangular(1e20*x);
  Boolean orderingOK = checkOrdering(4);
  Boolean foldOK = checkFold(7);
  Boolean supportOK = checkSupport(x);
equation
  assert(directOK, "Natural tridiagonal substitution must preserve the pivoted result");
  assert(sparseOK, "Panel cancellation, repeated solves, insufficient storage and singularity");
  assert(resumeOK, "Sparse LU must resume after the complete prefix with its pivot map intact");
  assert(bandOK, "Band factors must retain row exchanges, extra upper fill and the original ordering");
  assert(triangularOK, "Orient triangular inputs for direct substitution");
  assert(orderingOK, "Degree ties, repeated edges, disconnected components and minimum profile");
  assert(foldOK, "Folding must respect the band storage limit and preserve the order on rejection");
  assert(supportOK, "Require a full matching before elimination changes the numerical support");
end SparseKernelTests;
