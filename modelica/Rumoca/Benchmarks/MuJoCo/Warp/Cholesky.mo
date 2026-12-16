// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from NVIDIA Warp 1.20.1.
within Rumoca.Benchmarks.MuJoCo.Warp;
partial package Cholesky "Ordered upper Cholesky with a supplied reciprocal square root"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  replaceable partial function inverseSquareRoot "Reciprocal square root of a positive pivot"
    input Real pivot;
    output Real inverseRoot;
  end inverseSquareRoot;

  function factor "Factor a positive definite matrix in upper storage"
    input Real A[:, size(A, 1)] "Only the upper triangle is read";
    output Real U[size(A, 1), size(A, 1)];
  protected
    Integer n = size(A, 1);
    Real pivot;
    Real scale;
    Real entry;
  algorithm
    U := zeros(n, n);
    for row in 1:n loop
      pivot := A[row, row];
      for previous in 1:row - 1 loop
        pivot := fusedMultiplyAdd(-U[previous, row], U[previous, row], pivot);
      end for;
      assert(pivot > 0, "Upper Cholesky requires a positive pivot");
      scale := inverseSquareRoot(pivot);
      U[row, row] := pivot*scale;
      for column in row + 1:n loop
        entry := A[row, column];
        for previous in 1:row - 1 loop
          entry := fusedMultiplyAdd(-U[previous, row], U[previous, column], entry);
        end for;
        U[row, column] := entry*scale;
      end for;
    end for;
  end factor;

  function solveFactored "Solve transpose(U)*U*x=b with ordered substitutions"
    input Real U[:, size(U, 1)];
    input Real b[size(U, 1)];
    output Real x[size(b, 1)];
  protected
    Integer n = size(b, 1);
    Real diagonalReciprocal[n];
    Real entry;
  algorithm
    x := zeros(n);
    for row in 1:n loop
      diagonalReciprocal[row] := 1/U[row, row];
      entry := b[row];
      for previous in 1:row - 1 loop
        entry := fusedMultiplyAdd(-U[previous, row], x[previous], entry);
      end for;
      x[row] := entry*diagonalReciprocal[row];
    end for;
    for row in n:-1:1 loop
      entry := x[row];
      for next in n:-1:row + 1 loop
        entry := fusedMultiplyAdd(-U[row, next], x[next], entry);
      end for;
      x[row] := entry*diagonalReciprocal[row];
    end for;
  end solveFactored;

  partial function solveInterface "Input and solution of the symmetric system"
    input Real A[:, size(A, 1)];
    input Real b[size(A, 1)];
    output Real x[size(b, 1)];
  end solveInterface;

  annotation(Documentation(info = "<html>
<p>Each upper entry subtracts the completed row products in ascending
pivot order, with one rounding per subtraction. The reciprocal square
root of the pivot scales every entry in that row, including the diagonal.
Forward substitution visits the known values in ascending order and
backward substitution visits them in descending order. Both multiply by the
reciprocal of the stored diagonal.</p>
<p>The concrete package selects the reciprocal square root. Matching the
CUDA vendor tile requires binary32 and the reciprocal square root used by
that tile on the selected device. The input is finite and positive
definite. These operations apply to the padded matrix and right-hand side
when the caller uses a padded tile.</p>
</html>"));
end Cholesky;
