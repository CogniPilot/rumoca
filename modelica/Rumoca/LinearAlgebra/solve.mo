within Rumoca.LinearAlgebra;
function solve "Dense linear solve: blocked LU with partial pivoting"
  input Real A[:, size(A, 1)];
  input Real B[size(A, 1), :];
  input Real pivotTolerance(min=0.0) = 1.0e-12;
  output Real X[size(A, 1), size(B, 2)];
  output Boolean accepted "False when a pivot is no larger than pivotTolerance";
protected
  constant Integer maximumBlock = 32 "Block size for large systems";
  parameter Integer n = size(A, 1);
  parameter Integer tiles = div(n + maximumBlock - 1, maximumBlock);
  parameter Integer width = div(n + tiles - 1, tiles)
    "Tile size: the fewest tiles of at most maximumBlock, as even as they divide, so padding stays below one row per tile";
  parameter Integer padded = width * tiles;
  Real M[padded, padded]
    "A bordered by an identity block to whole tiles; L and U in place";
  Integer pivots[size(A, 1)] "Row exchanged with each row during elimination";
  Real Y[size(A, 1), size(B, 2)];
  Real diagonal[width, width];
  Real inverse[width, width];
  Real pivotRow[width];
  Integer k0;
  Integer i0;
  Integer j0;
  Integer c;
  Integer p;
  Real pivotMagnitude;
  Real factor;
algorithm
  assert(n > 0, "Linear solve requires a nonempty square matrix");
  M := identity(padded);
  M[1:n, 1:n] := A;
  pivots := 1:n;
  accepted := true;
  X := zeros(n, size(B, 2));
  for K in 1:tiles loop
    k0 := (K - 1) * width;
    // Panel: pivoted elimination of block column K. Each row update spans
    // the whole block; columns at or left of the pivot are masked off.
    for j in 1:width loop
      c := k0 + j;
      // A border column (c > n) is already eliminated: its pivot is the
      // identity's 1 and every entry below it is 0. It is not one of A's
      // pivots, so pivotTolerance does not apply to it.
      if c <= n then
        p := c;
        pivotMagnitude := abs(M[c, c]);
        for row in c + 1:padded loop
          if abs(M[row, c]) > pivotMagnitude then
            p := row;
            pivotMagnitude := abs(M[row, c]);
          end if;
        end for;
        // Written so that a NaN pivot is refused: every comparison with NaN
        // is false.
        if not (pivotMagnitude > pivotTolerance) then
          accepted := false;
        elseif accepted then
          if p <> c then
            M[{c, p}, :] := M[{p, c}, :];
            pivots[c] := p;
          end if;
          pivotRow := {if jj > j then M[c, k0 + jj] else 0.0 for jj in 1:width};
          for row in c + 1:padded loop
            factor := M[row, c] / M[c, c];
            M[row, k0 + 1:k0 + width] := M[row, k0 + 1:k0 + width] - factor * pivotRow;
            M[row, c] := factor;
          end for;
        end if;
      end if;
    end for;
    if accepted and K < tiles then
      // U12 := inv(L11) * A12: invert the unit lower diagonal tile once so
      // every block of the row is one tile product.
      diagonal := M[k0 + 1:k0 + width, k0 + 1:k0 + width];
      inverse := identity(width);
      for i in 2:width loop
        inverse[i, :] := inverse[i, :] - {if l < i then diagonal[i, l] else 0.0 for l in 1:width} * inverse;
      end for;
      for J in K + 1:tiles loop
        j0 := (J - 1) * width;
        M[k0 + 1:k0 + width, j0 + 1:j0 + width] := inverse * M[k0 + 1:k0 + width, j0 + 1:j0 + width];
      end for;
      // A22 := A22 - L21 * U12, one tile product per trailing tile.
      for I in K + 1:tiles loop
        i0 := (I - 1) * width;
        for J in K + 1:tiles loop
          j0 := (J - 1) * width;
          M[i0 + 1:i0 + width, j0 + 1:j0 + width] := M[i0 + 1:i0 + width, j0 + 1:j0 + width]
            - M[i0 + 1:i0 + width, k0 + 1:k0 + width] * M[k0 + 1:k0 + width, j0 + 1:j0 + width];
        end for;
      end for;
    end if;
  end for;

  if accepted then
    Y := B;
    for r in 1:n loop
      if pivots[r] <> r then
        Y[{r, pivots[r]}, :] := Y[{pivots[r], r}, :];
      end if;
    end for;
    for i in 2:n loop
      for rhs in 1:size(B, 2) loop
        Y[i, rhs] := Y[i, rhs] - sum(M[i, l] * Y[l, rhs] for l in 1:i - 1);
      end for;
    end for;
    for reverseIndex in 1:n loop
      p := n - reverseIndex + 1;
      for rhs in 1:size(B, 2) loop
        X[p, rhs] := (Y[p, rhs] - sum(M[p, l] * X[l, rhs] for l in n - reverseIndex + 2:n)) / M[p, p];
      end for;
    end for;
  end if;
  annotation(Documentation(info="<html>
<p>Solves A*X = B by LU factorization with partial pivoting in the blocked,
right-looking form of LAPACK <code>getrf</code>. A is bordered by an identity
block to a whole number of square tiles of up to 32 rows, so every block
operation has a static size. Each block column is eliminated with row
exchanges (the panel). The block row to its right is multiplied by the
inverse of the panel's unit lower diagonal tile. The trailing matrix then
takes one tile product per tile. The rows of B are exchanged in the same
order, then forward and back substitution give X.</p>
<p><code>accepted</code> is false when no remaining row offers a pivot
larger than <code>pivotTolerance</code> (a NaN pivot included); X is then zero. Only the pivots are checked: a NaN in B is not refused and gives NaN in X.</p>
</html>"));
end solve;
