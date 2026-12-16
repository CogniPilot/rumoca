// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.LinearAlgebra;
package MuJoCoCholesky "Dense lower Cholesky operations in MuJoCo 4.1 native order"
  import Rumoca.LinearAlgebra.MuJoCoBLAS;

  function factor "Factor the lower triangle with MuJoCo's pivot floor"
    input Real A[:, size(A, 1)] "Matrix with the lower triangle populated";
    input Real minimumDiagonal = 1e-15 "Floor for a diagonal before its square root";
    output Real lower[size(A, 1), size(A, 1)] "Lower factor, with the upper triangle preserved";
    output Integer rank "Number of pivots accepted before applying the floor";
  algorithm
    if size(A, 1) < 12 then
      (lower, rank) := factorSmall(A, minimumDiagonal);
    else
      (lower, rank) := factorPanels(A, minimumDiagonal);
    end if;
  end factor;

  function solveFactored "Solve lower*transpose(lower)*x=b in MuJoCo's substitution order"
    input Real lower[:, size(lower, 1)] "Lower-triangular Cholesky factor";
    input Real b[size(lower, 1)] "Right-hand side";
    output Real x[size(b, 1)];
  protected
    Integer n = size(b, 1);
    Integer blocks = div(n + 3, 4);
    Integer first;
    Integer last;
    Real inverseDiagonal[size(b, 1)];
    Real entry;
    Real upperPair;
    Real lowerPair;
    Boolean blockNonzero;
  algorithm
    x := b;
    for i in 1:n loop
      inverseDiagonal[i] := 1/lower[i, i];
    end for;
    for blockIndex in 1:blocks loop
      first := 4*(blockIndex - 1) + 1;
      last := min(first + 3, n);
      for row in 1:n loop
        if row >= first and row <= last then
          entry := x[row];
          if first > 1 then
            entry := entry - MuJoCoBLAS.groupedDot(lower[row, :], x, div(first - 1, 4), true);
          end if;
          for column in 1:n loop
            if column >= first and column < row then
              entry := entry - lower[row, column]*x[column];
            end if;
          end for;
          x[row] := entry*inverseDiagonal[row];
        end if;
      end for;
    end for;
    for blockIndex in blocks:-1:1 loop
      first := 4*(blockIndex - 1) + 1;
      last := min(first + 3, n);
      blockNonzero := false;
      for row in n:-1:1 loop
        if row >= first and row <= last then
          entry := x[row];
          for later in n:-1:1 loop
            if later > row and later <= last then
              entry := entry - lower[later, row]*x[later];
            end if;
          end for;
          x[row] := entry*inverseDiagonal[row];
          blockNonzero := blockNonzero or x[row] <> 0;
        end if;
      end for;
      if blockNonzero then
        for column in 1:n loop
          if column < first then
            if last - first == 3 then
              upperPair := lower[last, column]*x[last]
                + lower[last - 1, column]*x[last - 1];
              lowerPair := lower[first + 1, column]*x[first + 1]
                + lower[first, column]*x[first];
              x[column] := x[column] - (upperPair + lowerPair);
            else
              for row in n:-1:1 loop
                if row >= first and row <= last then
                  x[column] := x[column] - lower[row, column]*x[row];
                end if;
              end for;
            end if;
          end if;
        end for;
      end if;
    end for;
  end solveFactored;

  function update "Apply a signed rank-one modification to a lower Cholesky factor"
    input Real lower[:, size(lower, 1)] "Lower factor";
    input Real vector[size(lower, 1)] "Rank-one update vector";
    input Boolean add = true "Add the outer product when true, subtract it otherwise";
    output Real updated[size(lower, 1), size(lower, 1)];
    output Integer rank "Pivots accepted before applying the diagonal floor";
  protected
    Integer n = size(lower, 1);
    Real work[size(vector, 1)];
    Real oldDiagonal;
    Real pivot;
    Real diagonal;
    Real cosine;
    Real inverseCosine;
    Real sine;
    Real signedSine;
    Real nextEntry;
  algorithm
    updated := lower;
    work := vector;
    rank := n;
    for column in 1:n loop
      if work[column] <> 0 then
        oldDiagonal := updated[column, column];
        pivot := oldDiagonal*oldDiagonal
          + (if add then work[column]*work[column] else (-work[column])*work[column]);
        if not (pivot >= 1e-15) then
          pivot := 1e-15;
          rank := rank - 1;
        end if;
        diagonal := sqrt(pivot);
        cosine := diagonal/oldDiagonal;
        inverseCosine := 1/cosine;
        sine := work[column]/oldDiagonal;
        signedSine := if add then sine else -sine;
        updated[column, column] := diagonal;
        for row in 1:n loop
          if row > column then
            nextEntry := (updated[row, column] + signedSine*work[row])*inverseCosine;
            updated[row, column] := nextEntry;
            work[row] := cosine*work[row] - sine*nextEntry;
          end if;
        end for;
      end if;
    end for;
    annotation(Documentation(info = "<html>
<p>Each row receives the column rotations in the order used by
<code>mju_cholUpdate</code>. The rotations in a column share the diagonal
coefficients and act on distinct rows.</p>
</html>"));
  end update;

protected
  function factorSmall "Single-column factorization for small matrices"
    input Real A[:, size(A, 1)] "Matrix with the lower triangle populated";
    input Real minimumDiagonal = 1e-15 "Floor for a diagonal before its square root";
    output Real lower[size(A, 1), size(A, 1)] "Lower factor, with the upper triangle preserved";
    output Integer rank "Number of pivots accepted before applying the floor";
  protected
    Integer n = size(A, 1);
    Integer deficient;
  algorithm
    lower := A;
    rank := n;
    for column in 1:n loop
      (lower, deficient) := factorColumn(lower, column, minimumDiagonal);
      rank := rank - deficient;
    end for;
  end factorSmall;

  function factorPanels "Factor pairs of columns with a single-column fallback"
    input Real A[:, size(A, 1)] "Matrix with the lower triangle populated";
    input Real minimumDiagonal = 1e-15 "Floor for a diagonal before its square root";
    output Real lower[size(A, 1), size(A, 1)] "Lower factor, with the upper triangle preserved";
    output Integer rank "Number of pivots accepted before applying the floor";
  protected
    Integer n = size(A, 1);
    Integer first;
    Integer last;
    Integer deficient;
    Real pivot0;
    Real pivot1;
    Real diagonal0 = 0;
    Real diagonal1;
    Real inverse0 = 0;
    Real inverse1;
    Real coupling = 0;
    Real next0;
    Real left;
    Real right;
  algorithm
    lower := A;
    rank := n;
    for panel in 1:div(n, 2) loop
      first := 2*panel - 1;
      last := first + 1;
      pivot0 := lower[first, first] - panelDot(lower[first, :], lower[first, :], first);
      if pivot0 >= minimumDiagonal then
        diagonal0 := sqrt(pivot0);
        inverse0 := 1/diagonal0;
        coupling := (lower[last, first]
          - panelDot(lower[last, :], lower[first, :], first))*inverse0;
        pivot1 := lower[last, last]
          - panelDot(lower[last, :], lower[last, :], first, true, coupling*coupling);
      else
        pivot1 := pivot0;
      end if;
      if pivot1 >= minimumDiagonal then
        diagonal1 := sqrt(pivot1);
        inverse1 := 1/diagonal1;
        lower[first, first] := diagonal0;
        lower[last, first] := coupling;
        lower[last, last] := diagonal1;
        for row in 1:n loop
          if row > last then
            left := lower[row, first];
            if first > 1 then
              left := left - panelDot(lower[row, :], lower[first, :], first);
            end if;
            next0 := left*inverse0;
            right := lower[row, last]
              - panelDot(lower[row, :], lower[last, :], first, true, next0*coupling);
            lower[row, first] := next0;
            lower[row, last] := right*inverse1;
          end if;
        end for;
      else
        (lower, deficient) := factorColumn(lower, first, minimumDiagonal);
        rank := rank - deficient;
        (lower, deficient) := factorColumn(lower, last, minimumDiagonal);
        rank := rank - deficient;
      end if;
    end for;
    if mod(n, 2) == 1 then
      (lower, deficient) := factorColumn(lower, n, minimumDiagonal);
      rank := rank - deficient;
    end if;
  end factorPanels;

  function factorColumn "Single-column path for small matrices, a remainder or a deficient panel"
    input Real A[:, size(A, 1)];
    input Integer column;
    input Real minimumDiagonal;
    output Real lower[size(A, 1), size(A, 1)];
    output Integer deficient;
  protected
    Real pivot;
    Real inverse;
  algorithm
    lower := A;
    pivot := A[column, column];
    if column > 1 then
      pivot := pivot - MuJoCoBLAS.dot(A[column, :], A[column, :], column - 1);
    end if;
    deficient := if pivot >= minimumDiagonal then 0 else 1;
    lower[column, column] := sqrt(if deficient == 0 then pivot else minimumDiagonal);
    inverse := if deficient == 0 then 1/lower[column, column] else 0;
    for row in 1:size(A, 1) loop
      if row > column then
        lower[row, column] := if deficient <> 0 then 0 else
          if column == 1 then A[row, column]*inverse else
            (A[row, column] - MuJoCoBLAS.dot(A[row, :], A[column, :], column - 1))*inverse;
      end if;
    end for;
  end factorColumn;

  function panelDot "Combine a panel prefix, its two-element remainder and the new entry"
    input Real a[:];
    input Real b[size(a, 1)];
    input Integer first;
    input Boolean hasPanelEntry = false;
    input Real panelEntry = 0 "Product of two entries just computed for the current panel";
    output Real result;
  protected
    Integer groups = div(first - 1, 4);
    Integer prefix = 4*groups;
    Real tail;
  algorithm
    result := MuJoCoBLAS.groupedDot(a, b, groups, false);
    if mod(first - 1, 4) == 2 then
      tail := a[prefix + 1]*b[prefix + 1] + a[prefix + 2]*b[prefix + 2];
      result := result + (if hasPanelEntry then tail + panelEntry else tail);
    elseif hasPanelEntry then
      result := result + panelEntry;
    end if;
  end panelDot;

  annotation(Documentation(info = "<html>
<p>Uses the dense factorization and substitution order of
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_util_solve.c\">MuJoCo 4.1.0</a>.
The reduction tree, two-column panels, single-column fallback, reciprocal
scaling, and four-row substitution blocks are expressed in Modelica.
The operation order is intended for binary64 with separate product and sum rounding.</p>
</html>"));
end MuJoCoCholesky;
