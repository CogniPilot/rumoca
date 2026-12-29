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

  MatrixVectorProducts products;
  RepeatedCholesky repeated;
  constant Integer parent[5] = Tree.expandRoot({0,1,1,3},2);
  constant Integer starts[6] = Tree.rowStarts(parent);
  constant Integer columns[13] = Tree.columnIndices(parent,13,starts);
  parameter Real x = 2.0;
  Real answer[2,3];
  Boolean solved;
  Boolean keep[3];
  Integer rank;
  Real treeAnswer[5];
  Boolean treeSolved;
equation
  (answer,solved) = Symmetric.solveEquilibrated([4,1;1,x],[6,7,5;5,0,3]);
  assert(solved and max(abs(answer-[1,2,1;2,-1,1])) < 1e-12,
    "Diagonal equilibration must support an arbitrary number of right-hand sides");
  (keep,rank) = Symmetric.independentRows([1,x,0;x,4,0;0,0,1],2.220446049250313e-16);
  assert(rank == 2 and keep[1] and not keep[2] and keep[3], "Stable rank selection on a dependent pair");
  (treeAnswer,treeSolved) = Tree.solve({5,1,5,1,1,5,1,1,5,1,1,1,5},
    {9,9,7,8,8},starts,columns);
  assert(treeSolved and max(abs(treeAnswer-ones(5))) < 1e-12, "Ancestry solve on an expanded root");
end FactorizationTests;
