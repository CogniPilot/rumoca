// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model FactorizationTests "Reusable matrix operations with explicit reduction and pivot order"
  import Symmetric = Rumoca.LinearAlgebra.SymmetricMatrix;
  import Tree = Rumoca.LinearAlgebra.Sparse.TreeLDL;
  model MatrixVectorProducts "Even, odd and single-column reductions with an unpaired final term"
    import Products = Rumoca.LinearAlgebra.FusedProducts;
    function check
      input Real x;
      output Real error;
    protected
      Real one[2], even[2], odd[2], cancellation[1];
    algorithm
      one := Products.matvec([1;-2],{x});
      even := Products.matvec([1,2,3,4; 4,3,2,1],{1.0,x,-1.0,-x});
      odd := Products.matvec([1,2,3,4,5; 4,3,2,1,6],{1.0,x,-1.0,-x,x});
      cancellation := Products.matvec([1e20,1,-1e20,1],fill(1.0,4));
      error := max(abs(one-{x,-2*x}))+max(abs(even-{-2-2*x,2+2*x}))
        +max(abs(odd-{-2+3*x,2+8*x}))+abs(cancellation[1]-2);
    end check;
    Real error;
  equation
    error = check(0.5);
    assert(error == 0, "Preserve both partial sums and include a final unpaired column exactly once");
  end MatrixVectorProducts;

  model PivotRounding "The factorization and the independent pivot use the supplied inverse root"
    import C = Rumoca.LinearAlgebra.ColumnCholesky;
    function estimateHalf
      input Real x;
      output Real y;
    algorithm
      y := 0.5/sqrt(x);
    end estimateHalf;
    function diagonal = C.pivot(redeclare function estimate = estimateHalf);
    function solve = C.solve(redeclare function inverseRoot = estimateHalf);
    Real pair[2], factor[1,1], solution[1];
  equation
    pair = diagonal({4.0});
    (solution,factor) = solve([4.0],{4.0});
    assert(abs(pair[1]-1.375) < 1e-14 and abs(pair[2]-0.34375) < 1e-14 and
      abs(factor[1,1]-pair[1]) < 1e-14 and abs(solution[1]-0.47265625) < 1e-14,
      "A non-default inverse root must survive the nested pivot specialization");
  end PivotRounding;

  model RepeatedCholesky "Use a second right-hand side across a 32-column boundary"
    import Cholesky = Rumoca.LinearAlgebra.ColumnCholesky;
    function check
      input Real diagonal;
      output Real error;
    protected
      Real matrix[35,35], factor[35,35];
      Real x[35], y[35], first[35], second[35];
    algorithm
      // The rank-one term couples all columns, including the trailing three.
      matrix := diagonal*identity(35)+fill(0.25,35,35);
      x := {0.25*i for i in 1:35};
      y := {0.5*mod(i,5)-1 for i in 1:35};
      (first,factor) := Cholesky.solve(matrix,diagonal*x+fill(sum(x)/4,35));
      second := Cholesky.solveFactored(factor,diagonal*y+fill(sum(y)/4,35));
      error := max(abs(first-x))+max(abs(second-y));
    end check;
    Real error;
  equation
    error = check(2);
    assert(error < 1e-10, "Cholesky and repeated triangular solves must recover both vectors");
  end RepeatedCholesky;

  model PackedProjection "Project two source rows to the same reduced coordinate"
    import Coordinates = Rumoca.LinearAlgebra.Sparse.SymmetricProjection;
    constant Integer sourceRow[6]={1,2,2,3,3,3};
    constant Integer sourceColumn[6]={1,1,2,1,2,3};
    constant Integer coordinate[3]={1,1,2};
    constant Integer slot[6]={1,1,1,2,2,3};
    constant Real multiplicity[6]={1,2,1,1,1,1};
    Real reducedMass[3];
    Real reducedEffort[2];
  initial equation
    assert(Coordinates.validMapping(sourceRow,sourceColumn,coordinate,
      {1,2,4},{1,1,2},slot,multiplicity),"Identified off-diagonal inertia needs a factor of two");
    assert(not Coordinates.validMapping(sourceRow,sourceColumn,coordinate,
      {1,2,4},{1,1,2},slot,ones(6)),"Reject a missing off-diagonal contribution");
    assert(not Coordinates.validMapping({1},{1},{1,3},
      {1,2,4},{1,1,2},{1},{1.0}),"An unmapped matrix row still contributes to the vector");
  equation
    (reducedMass,reducedEffort)=Coordinates.project({2,1,4,3,-1,5},
      {time,2,3},sourceRow,sourceColumn,coordinate,{1,2,1},slot,multiplicity,2,3);
    assert(max(abs(reducedMass-{22,1,5})) < 1e-12 and
      max(abs(reducedEffort-{time+4,3})) < 1e-12,"Match the reduced inertia and effort");
  end PackedProjection;

  PackedProjection projection;
  PivotRounding rounding;
  MatrixVectorProducts products;
  RepeatedCholesky repeated;
  constant Integer parent[5] = Tree.expandRoot({0,1,1,3},2);
  constant Integer starts[6] = Tree.rowStarts(parent);
  constant Integer columns[13] = Tree.columnIndices(parent,13,starts);
  parameter Real x = 2.0;
  Real answer[2,3];
  Real original[6,6] = {{x+i*6+j for j in 1:6} for i in 1:6};
  Real packed[21];
  Real mirrored[6,6];
  Real vector[3];
  Boolean solved;
  Boolean keep[3];
  Integer rank;
  Real treeAnswer[5];
  Boolean treeSolved;
equation
  packed = Symmetric.pack(original);
  mirrored = Symmetric.unpack(6,packed);
  assert(packed[7] == original[2,2] and packed[21] == original[6,6] and
    max(abs(mirrored-{{original[min(i,j),max(i,j)] for j in 1:6} for i in 1:6})) < 1e-12,
    "The packed upper triangle is in row-major order");
  vector = Symmetric.solveDenseVector([5,1,x;1,2,0;x,0,7],{9,-3,23});
  assert(max(abs(vector-{1,-2,3})) < 1e-12,"Transposed factor columns solve a dense SPD system");
  (answer,solved) = Symmetric.solveEquilibrated([4,1;1,x],[6,7,5;5,0,3]);
  assert(solved and max(abs(answer-[1,2,1;2,-1,1])) < 1e-12,
    "Diagonal equilibration must support an arbitrary number of right-hand sides");
  (keep,rank) = Symmetric.independentRows([1,x,0;x,4,0;0,0,1],2.220446049250313e-16);
  assert(rank == 2 and keep[1] and not keep[2] and keep[3], "Stable rank selection on a dependent pair");
  (treeAnswer,treeSolved) = Tree.solve({5,1,5,1,1,5,1,1,5,1,1,1,5},
    {9,9,7,8,8},starts,columns);
  assert(treeSolved and max(abs(treeAnswer-ones(5))) < 1e-12, "Ancestry solve on an expanded root");
end FactorizationTests;
