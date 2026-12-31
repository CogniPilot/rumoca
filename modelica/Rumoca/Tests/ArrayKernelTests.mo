// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model ArrayKernelTests "Exercise dimension-generic linear algebra through its ordinary Modelica API"
  import T = Rumoca.LinearAlgebra.Transformations;
  function checkPivotedLU
    import LU = Rumoca.LinearAlgebra.ColumnLU;
    input Real a;
    output Boolean ok;
  protected
    Real factors[3,3], singular[2,2];
    Integer pivots[3], unused[2];
    Integer ptr[7], row[6];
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
      (ptr,row) := LU.pattern(factors);
      (y,accepted) := LU.solveListed(factors,pivots,ptr,row,{1,3,4});
      ok := ok and accepted and max(abs(y-x)) == 0;
    end if;
  end checkPivotedLU;

  function checkSupport "A rounded last pivot cannot repair a missing determinant term"
    import LU = Rumoca.LinearAlgebra.ColumnLU;
    import Rumoca.LinearAlgebra.StructuralRank.singletonPivots;
    import Rumoca.LinearAlgebra.factorDense;
    import Rumoca.LinearAlgebra.reduceAugmented;
    input Real a;
    output Boolean ok;
  protected
    Real factors[3,3], reduced[4,3];
    Integer pivots[3], forced[4];
    Boolean accepted;
  algorithm
    (factors,pivots,accepted) := LU.factor([5,1,3;3,0,0;1,0,0]);
    ok := not accepted;
    (factors,pivots,accepted) := factorDense([5,1,3;3,0,0;1,0,0],0);
    ok := ok and not accepted;
    (reduced,accepted) := reduceAugmented([5,3,1;1,0,0;3,0,0;1,2,3]);
    ok := ok and not accepted;
    (factors,pivots,accepted) := LU.factor([0,1,0;0,0,a*1e-200;1,0,0]);
    ok := ok and accepted;
    // Two rows force the first coordinate. Its removal fixes the second,
    // leaving two coupled coordinates, neither of which is forced.
    forced := singletonPivots({1,4,6,7,8},{1,2,3,3,4,4,4});
    ok := ok and forced[1]==1 and forced[2]==3 and forced[3]==0 and forced[4]==0;
  end checkSupport;

  function checkRowReduction
    import reduce = Rumoca.LinearAlgebra.reduceAugmented;
    input Real a;
    output Boolean ok;
  protected
    Real reduced[4,2], singular[3,2];
    Boolean accepted, singularAccepted;
  algorithm
    (reduced,accepted) := reduce([a,-a;1,3;3,1;0,8]);
    (singular,singularAccepted) := reduce([1,a;2,4;3,6]);
    ok := accepted and not singularAccepted
       and max(abs(reduced-[1,0;0,1;1,1;-1,2])) < 1e-12;
  end checkRowReduction;

  function checkProducts
    import C = Rumoca.LinearAlgebra.ColumnOperations;
    import N = Rumoca.LinearAlgebra.NewtonScaling;
    input Real x;
    output Boolean ok;
  protected
    Real a[10] = {1e16,1.0,-1e16,1.0,-1e16,1.0,1e16,1.0,5.0,7.0};
    Real b[10] = fill(1.0,10);
    Real matrix[2,3] = [x,1,-1;1e16,1,-1e16];
    Real rows[10,3] = [99,99,99; 1e16,1,-1e16; x,1,0; 0,-x,1; 0,0,1;
                        1,0,0; 0,1,0; -1,-1,0; 1,-1,x; 99,99,99];
    Real products[8];
    Real vector[3];
  algorithm
    vector := C.multiply([x,1; -1,0; 0,1],{3,1});
    vector := C.subtractMultiple(vector,1.0,{1,-1,1});
    vector := C.normalized(vector,x);
    products := C.orderedRowBlock(rows,{1,1,1},2);
    ok := C.dotFrom(a,b,1) == 16.0 and C.dotFrom(a,b,9) == 12.0
       and max(abs(C.addOuterProduct([x,1,0;0,0,1],{1,-1},{x,0,3})-[4,1,3;-2,0,-2])) == 0.0
       and C.orderedRowDot(matrix,{3,2,1},1) == 7.0
       and C.orderedRowDot(matrix,{1,1,1},2) == 0.0
       and max(abs(products-{0,3,-1,1,1,1,-2,2})) == 0.0
       and N.residualEntry(3,-x) == 1.5
       and N.consistentRow(0,0,0.25) and N.consistentRow(0.5,x,0.25)
       and not N.consistentRow(0.25,0,0.25) and not N.consistentRow(0.25,0.5,0.25)
       and C.orderedDot({1e16,1,-1e16},{1,1,1}) == 0
       and C.dotFrom(a,b,11) == 0.0 and C.normFrom({x,3,4},2) == 5
       and max(abs(vector-{3,-1,0})) < 1e-12;
  end checkProducts;

  function checkQR
    import QR = Rumoca.LinearAlgebra.ColumnQR;
    input Real x;
    output Boolean ok;
  protected
    Real A[4,3] = [x,0,0;0,0,-4;0,3,0;0,0,0];
    Real B[2,3] = [0,1,0;-x,0,x];
    Real tall[3], wide[2], work[4,3], other[2,3];
    Real moved[10,3] = zeros(10,3);
    Real rotated[3,3] = [8,7,0;0,1,0;0,0,3];
    Real orthogonal[6,3] = [0,-1,0;x,0.5,0;x,0.5,0;x,0.5,0;x,0.5,0;0,0,0.75];
    Real peaks[3], swapped[10,3], changed[3,3], dropped[6,3];
  algorithm
    (tall,work) := QR.pivots(A);
    (wide,other) := QR.pivots(B);
    ok := QR.pivotColumn(B,1) == 1 and QR.leadingPivot(A) == tall[1]
       and max(abs(tall-{4,3,2})) < 1e-12 and max(abs(wide-{2,1})) < 1e-12;
    // The first swap displaces a peak in the tail after a full eight-row block.
    moved[9,1] := -x;
    moved[1,2] := 9;
    moved[10,3] := 5;
    (peaks,swapped) := QR.pivots(moved);
    ok := ok and max(abs(peaks-{9,5,2})) < 1e-12;
    // The first reflection eliminates the 7, leaving column three next.
    (peaks,changed) := QR.pivots(rotated);
    ok := ok and max(abs(peaks-{8,3,1})) < 1e-12;
    // Even a zero projection retires row one. Column two loses its only
    // unit entry and its four remaining halves lose to the 0.75 entry.
    (peaks,dropped) := QR.pivots(orthogonal);
    ok := ok and max(abs(peaks-{4,0.75,1})) < 1e-12;
  end checkQR;

  function checkSVD
    import SVD = Rumoca.LinearAlgebra.ThinSVD;
    input Real x;
    output Boolean ok;
  protected
    Real U[3,2], V[2,2], s[2], solution[2], minimum[3], axis[3];
    Boolean accepted, solved;
  algorithm
    // Equal column norms require a rotation. The third row is independent of the solution.
    (U,V,s,accepted) := SVD.factor([x,1;1,x;0,0]);
    (solution,solved) := SVD.solve(U,V,s,{0,3,7},0.0);
    ok := accepted and solved and max(abs(solution-{-1,2})) < 1e-12
       and abs(s[SVD.weakest(s)]-1.0) < 1e-12;
    (V,U,s,accepted) := SVD.factor([x,0,x;0,1,0]);
    (minimum,solved) := SVD.solve(V,U,s,{4,3},0.0);
    ok := ok and accepted and solved and max(abs(minimum-{1,3,1})) < 1e-12;
    (U,V,s,accepted) := SVD.factorTall([x,0;0,0;0,0]);
    (solution,solved) := SVD.solve(U,V,s,{4,2,1},x);
    axis := SVD.direction(U,SVD.weakest(s));
    ok := ok and accepted and solved and max(abs(solution)) == 0.0
       and max(abs(axis-{0,1,0})) < 1e-12;
  end checkSVD;

  function checkProjectedSVD
    import SVD = Rumoca.LinearAlgebra.ThinSVD;
    input Real x;
    output Boolean ok;
  protected
    Real directions[3,2], row[1,2], s[2], step[3];
    Boolean accepted, solved;
  algorithm
    // Factor the transpose and apply the same rotations to the residual row.
    (directions,row,s,accepted) := SVD.factorWithRows([x,1;1,x;0,0],[0,3]);
    (step,solved) := SVD.solveProjected(directions,s,row[1,:],0.0);
    ok := accepted and solved and max(abs(step-{-1,2,0})) < 1e-12;
    (directions,row,s,accepted) := SVD.factorWithRows([1,x;1,x;0,0],[2,4]);
    (step,solved) := SVD.solveProjected(directions,s,row[1,:],1e-14);
    ok := ok and accepted and solved and max(abs(step-{1,1,0})) < 1e-12;
  end checkProjectedSVD;

  function checkScaledSVD
    import SVD = Rumoca.LinearAlgebra.ThinSVD;
    input Real x;
    output Boolean ok;
  protected
    Real scale = 1e-305;
    Real U[3,3], V[3,3], s[3], step[3], axis[3];
    Boolean accepted, solved;
  algorithm
    // The first row vanishes. The minimum-norm solution is the sum of the other two.
    (U,V,s,accepted) := SVD.factorTall(scale*[0,0,0; -3,0,-x; -3,x,0]);
    (step,solved) := SVD.solve(U,V,s,{0,22*scale,22*scale},scale*0.01);
    ok := accepted and solved and max(abs(step-{-6,2,-2})) < 1e-12;
    (U,V,s,accepted) := SVD.factorTall(1e-120*[0,0,0; -3,0,-x; -3,x,0]);
    axis := SVD.direction(U,SVD.weakest(s));
    ok := ok and accepted and max(abs(axis-{1,0,0})) < 1e-12;
    (U,V,s,accepted) := SVD.factorTall([0,0,0; -3,0,-x; -3,x,0]);
    axis := SVD.direction(U,SVD.weakest(s));
    ok := ok and accepted and max(abs(axis-{1,0,0})) < 1e-12;
  end checkScaledSVD;

  function checkBlockSVD
    import SVD = Rumoca.LinearAlgebra.ThinSVD;
    input Real x;
    output Boolean ok;
  protected
    Real A[4,4] = [1,0,0,0; 1,x,0,0; 0,1,1,0; 0,0,0,3];
    Real U[4,4], V[4,4], s[4], step[4];
    Integer next[4];
    Real B[6,6] = [1,0,0,0,1,0; 0,1,0,x,0,0; 0,0,1,0,x,0;
                   0,0,0,1,0,0; 0,0,0,0,1,0; 0,0,0,0,0,1];
    Real left[6,6], right[6,6], sigma[6], result[6];
    Integer links[6];
    Boolean accepted, solved;
  algorithm
    // Rotating columns one and two introduces overlap with column three.
    next := SVD.columnSuccessors(A);
    (U,V,s,accepted) := SVD.factorTall(A);
    (step,solved) := SVD.solve(U,V,s,{1,5,5,-3},0.0);
    ok := accepted and solved and max(abs(next-{2,3,0,0})) == 0
       and max(abs(step-{1,2,3,-1})) < 1e-12;
    // Columns 1 and 3 meet only through 5. The disjoint pair 2,4
    // remains separate even though the two groups are interleaved.
    links := SVD.columnSuccessors(B);
    (left,right,sigma,accepted) := SVD.factorTall(B);
    (result,solved) := SVD.solve(left,right,sigma,{-1,5,-2,3,-2,4},0.0);
    ok := ok and accepted and solved and max(abs(links-{3,4,5,0,0,0})) == 0
       and max(abs(result-{1,-1,2,3,-2,4})) < 1e-12;
  end checkBlockSVD;

  function checkScaling
    import S = Rumoca.LinearAlgebra.ColumnScaling;
    input Real x;
    output Boolean ok;
  protected
    Real A[2,3] = [1e17,0,0;0,1,-1];
    Real raised[2], shares[3], weighted[2,3], rhs[2], rcond, threshold;
    Boolean changed;
  algorithm
    (raised,shares,weighted,changed) := S.weights(A,zeros(2,3),1.1102230246251565e-16);
    rhs := S.correctionRhs({-1,x},raised);
    ok := S.hasLowLines(A) and changed and raised[1] == 1 and raised[2] == 72057594037927936.0
       and rhs[1] == 1 and rhs[2] == -x*raised[2] and weighted[2,3] == -raised[2];
    (raised,shares,weighted,changed) := S.weights(A,fill(16.0,2,3),1.1102230246251565e-16);
    (rcond,threshold) := S.conditioning(A,{1e16,1e12},1e-5);
    ok := ok and not changed and min(raised) == 1 and max(raised) == 1
       and min(shares) == 1 and max(shares) == 1 and max(abs(weighted-A)) == 0
       and abs(rcond-1e-5) < 1e-18 and abs(threshold-3e-5) < 1e-18
       and abs(S.correctionCutoff(A,{4,1},1e-5) - 1.2e-4) < 1e-18;
  end checkScaling;

  function checkBasis
    import B = Rumoca.LinearAlgebra.ColumnBasis;
    import C = Rumoca.LinearAlgebra.ColumnOperations;
    input Real x;
    output Boolean ok;
  protected
    Real half = 0.7071067811865476;
    Real A[3,3] = [half,0,1;half,half,0;0,half,0];
    Real work[3,3], plain[3];
    Boolean free[3], finite, accepted;
    Real large[2,3] = [1e17,0,0;0,1,-1];
    Real weighted[2,3] = [1e17,0,0;0,1e17,-1e17];
    Real tied[2,3] = [x,x,0;0,0,1];
    Integer directions[3,3];
  algorithm
    // Rebuild the seed on a new matrix. Subtracting the first direction
    // introduces row one into the second direction and row two into the third.
    directions := [1,0,0;2,0,0;2,0,0];
    (directions,work,finite,accepted) := B.extendBasis(A,ones(3),{-1,-1,-1},directions,1e-15);
    ok := finite and accepted and directions[2,1] == 1 and directions[3,1] == 2
       and directions[1,2] == 2 and directions[2,2] == 1 and directions[3,2] == 3;
    plain := {1.0,0.0,0.0};
    for pass in 1:2 loop
      for j in 1:2 loop
        plain := C.subtractMultiple(plain,C.dotFrom(work[:,j],plain,1),work[:,j]);
      end for;
    end for;
    plain := C.normalized(plain,C.normFrom(plain,1));
    ok := ok and plain[3] <> 0.0 and directions[2,3] == 1 and directions[3,3] == 3;
    for i in 1:3 loop
      ok := ok and work[i,3] == plain[i];
    end for;
    (free,finite,accepted) := B.independent(tied,tied,ones(3),{1,1,1},false);
    ok := ok and finite and accepted and free[1] and not free[2] and not free[3];
    (free,finite,accepted) := B.independent(tied,tied,ones(3),{-1,-1,1},false);
    ok := ok and finite and not accepted;
    (free,finite,accepted) := B.independent(large,weighted,ones(3),{1,1,2},false);
    ok := ok and finite and not accepted;
    (free,finite,accepted) := B.independent(large,weighted,ones(3),{1,1,2},true);
    ok := ok and finite and accepted and not free[1] and not free[2] and free[3];
  end checkBasis;

  parameter Real x = 2.0;
  Boolean luOK = checkPivotedLU(x);
  Boolean supportOK = checkSupport(x);
  Boolean reductionOK = checkRowReduction(x);
  Boolean productsOK = checkProducts(x);
  Boolean qrOK = checkQR(x);
  Boolean svdOK = checkSVD(x);
  Boolean projectedOK = checkProjectedSVD(x);
  Boolean scaledSvdOK = checkScaledSVD(x);
  Boolean blockSvdOK = checkBlockSVD(x);
  Boolean scalingOK = checkScaling(x);
  Boolean basisOK = checkBasis(x);
equation
  assert(T.accumulate(T.scaleEntry(3,2),-0.5,4) == 4, "Combine two weighted entries");
  assert(T.difference(T.addEntry(x,1),x) == 1, "Accumulate an entry and form its residual");
  assert(luOK, "Tied pivots, repeated right-hand sides and a singular matrix");
  assert(supportOK, "Require distinct supporting rows without imposing a pivot magnitude cutoff");
  assert(reductionOK, "Pivoted row reduction with simultaneous right-hand sides");
  assert(productsOK, "Ordered dot products, empty tails and column updates");
  assert(qrOK, "Tied pivot and diagonal magnitudes of tall and wide matrices");
  assert(svdOK, "Least squares, minimum norm, strict cutoff and a missing direction");
  assert(projectedOK, "One residual row recovers the minimum-norm step with and without rank loss");
  assert(scaledSvdOK, "Uniform scaling preserves convergence and the minimum-norm solution");
  assert(blockSvdOK, "Only skip Jacobi pairs in blocks with disjoint row support");
  assert(scalingOK, "Column scale, current rounding bounds and rank thresholds");
  assert(basisOK, "Support growth, tied columns, dependent directions and weighted retries");
end ArrayKernelTests;
