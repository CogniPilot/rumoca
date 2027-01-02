// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
package TreeLDL "Leaf-first transpose(L) * D * L on a parent-ordered sparsity pattern"
  function expandRoot "Expand a root block into a chain of scalar coordinates"
    input Integer nodeParent[:];
    input Integer rootWidth(min=1);
    output Integer parent[size(nodeParent,1)+rootWidth-1];
  algorithm
    assert(size(nodeParent,1) >= 1 and rootWidth >= 1, "The tree needs a root node and a positive root width");
    assert(nodeParent[1] == 0, "Tree matrix root must have parent zero");
    parent := fill(0,size(parent,1));
    for i in 2:rootWidth loop
      parent[i] := i-1;
    end for;
    for i in 2:size(nodeParent,1) loop
      assert(nodeParent[i] > 0 and nodeParent[i] < i, "Tree matrix parents must precede their children");
      parent[rootWidth+i-1] := rootWidth+nodeParent[i]-1;
    end for;
  end expandRoot;

  function rowStarts "One-based offsets for the lower triangle's ancestor chains and diagonals"
    input Integer parent[:];
    output Integer start[size(parent,1)+1];
  protected
    Integer count;
  algorithm
    start := fill(1,size(start,1));
    for i in 1:size(parent,1) loop
      assert(parent[i] >= 0 and parent[i] < i, "Matrix coordinates must be parent-ordered");
      count := if parent[i] == 0 then 1 else 1+start[parent[i]+1]-start[parent[i]];
      start[i+1] := start[i]+count;
    end for;
  end rowStarts;

  function columnIndices "Increasing ancestor coordinates with the row's diagonal last"
    input Integer parent[:];
    input Integer entries;
    input Integer start[size(parent,1)+1] = rowStarts(parent);
    output Integer column[entries];
  protected
    Integer coordinate;
    Integer slot;
  algorithm
    assert(start[size(start,1)] == entries+1, "Tree matrix storage must match the ancestry pattern");
    column := fill(1,size(column,1));
    for i in 1:size(parent,1) loop
      coordinate := i;
      slot := start[i+1]-1;
      while slot >= start[i] loop
        column[slot] := coordinate;
        coordinate := parent[coordinate];
        slot := slot-1;
      end while;
    end for;
  end columnIndices;

  function rowIndices "Row coordinate for each lower-triangle ancestry entry"
    input Integer start[:];
    input Integer entries;
    output Integer row[entries];
  protected
    Integer slot;
  algorithm
    assert(size(start,1) >= 1, "Tree matrix requires a row offset");
    assert(start[1] == 1 and start[size(start,1)] == entries+1,
      "Tree matrix storage must match the row offsets");
    row := fill(0,entries);
    for i in 1:(size(start,1)-1) loop
      assert(start[i] >= 1 and start[i] < start[i+1] and start[i+1] <= entries+1,
        "Each tree matrix row must contain its diagonal");
      slot := start[i];
      while slot < start[i+1] loop
        row[slot] := i;
        slot := slot + 1;
      end while;
    end for;
  end rowIndices;

  function packLower "Extract a proven tree-pattern matrix. All omitted entries must already be zero"
    input Real matrix[:,size(matrix,1)];
    input Integer start[size(matrix,1)+1];
    input Integer column[:];
    input Boolean symmetrize = false;
    output Real packed[size(column,1)];
  protected
    Integer slot;
    Integer j;
  algorithm
    packed := zeros(size(column,1));
    for i in 1:size(matrix,1) loop
      slot := start[i];
      while slot < start[i+1] loop
        j := column[slot];
        packed[slot] := if symmetrize then 0.5*(matrix[i,j]+matrix[j,i]) else matrix[i,j];
        slot := slot+1;
      end while;
    end for;
  end packLower;

  // Leaf-first elimination, substitution order and four-lane sparse dot sum
  // adapted to Modelica from MuJoCo 3.11.0 (Apache-2.0).
  // Copyright 2021 DeepMind Technologies Limited.
  // https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_core_smooth.c#L1847-L1953
  // https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_util_sparse.h#L170-L198
  function factor "Factor a symmetric tree matrix as transpose(L)*D*L"
    input Real packed[:];
    input Integer start[:] "One-based ancestry row starts with an end sentinel";
    input Integer column[size(packed,1)];
    output Real lower[size(packed,1)] "Unit lower factor, with D in its stored diagonal slots";
    output Real inverseDiagonal[size(start,1)-1];
    output Boolean ok "False if a pivot cannot safely be inverted";
  algorithm
    (lower,inverseDiagonal,ok) := factorWithPivotWindow(packed,start,column,1.0e-300,1.0e300);
  end factor;

  function factorScaled "Equilibrate the diagonal and qualify each pivot in the selected precision"
    input Real packed[:];
    input Integer start[:];
    input Integer column[size(packed,1)];
    input Real epsilon "Machine epsilon of the evaluation format, e.g. 2^(-23) for binary32";
    output Real lower[size(packed,1)];
    output Real inverseDiagonal[size(start,1)-1];
    output Real inverseScale[size(start,1)-1] "Reciprocal square roots of the original diagonal";
    output Boolean ok;
  protected
    Real normalized[size(packed,1)];
    Real diagonal;
    Integer j;
    Integer slot;
  algorithm
    assert(epsilon >= 2.220446049250313e-16 and epsilon < 1,
      "Tree matrix requires an epsilon for binary64 or lower precision");
    lower := zeros(size(packed,1));
    inverseDiagonal := zeros(size(start,1)-1);
    inverseScale := zeros(size(start,1)-1);
    ok := false;
    for i in 1:size(inverseScale,1) loop
      diagonal := packed[start[i+1]-1];
      if not (diagonal > 0) then
        return;
      end if;
      inverseScale[i] := 1/sqrt(diagonal);
      if not (inverseScale[i] > 0) then
        return;
      end if;
    end for;
    normalized := zeros(size(packed,1));
    for i in 1:size(inverseScale,1) loop
      slot := start[i];
      while slot < start[i+1]-1 loop
        j := column[slot];
        normalized[slot] := (packed[slot]*min(inverseScale[i],inverseScale[j]))
          *max(inverseScale[i],inverseScale[j]);
        slot := slot+1;
      end while;
      normalized[start[i+1]-1] := 1;
    end for;
    (lower,inverseDiagonal,ok) := factorWithPivotWindow(
      normalized,start,column,size(inverseScale,1)*epsilon,2);
  end factorScaled;

  function solveScaled "Solve another right-hand side against an accepted equilibrated factor"
    input Real lower[:];
    input Real rhs[:];
    input Real inverseDiagonal[size(rhs,1)];
    input Real inverseScale[size(rhs,1)];
    input Integer start[size(rhs,1)+1];
    input Integer column[size(lower,1)];
    output Real solution[size(rhs,1)];
  algorithm
    solution := solveFactored(lower,rhs .* inverseScale,inverseDiagonal,start,column) .* inverseScale;
  end solveScaled;

protected
  function eliminateRow "Eliminate one leaf from a packed tree without changing the row order"
    input Real incoming[:];
    input Integer start[:];
    input Integer column[size(incoming,1)];
    input Integer first;
    input Integer diagonal;
    input Real inverse;
    output Real lower[size(incoming,1)];
  protected
    Integer slot;
    Integer ancestor;
    Integer target;
    Integer source;
    Integer endTarget;
    Real multiplier;
  algorithm
    lower := incoming;
    slot := diagonal-1;
    while slot >= first loop
      ancestor := column[slot];
      multiplier := lower[slot]*inverse;
      target := start[ancestor];
      endTarget := start[ancestor+1];
      source := first;
      // An ancestor row is a prefix of the leaf row, so elimination
      // updates only represented entries and introduces no fill.
      while target < endTarget loop
        lower[target] := lower[target]-multiplier*lower[source];
        target := target+1;
        source := source+1;
      end while;
      // Each remaining ancestor reads a strictly shorter prefix of this
      // row. The unscaled entry at slot has just had its last use.
      lower[slot] := multiplier;
      slot := slot-1;
    end while;
  end eliminateRow;

  function factorWithPivotWindow
    input Real packed[:];
    input Integer start[:];
    input Integer column[size(packed,1)];
    input Real minimumPivot;
    input Real maximumPivot;
    output Real lower[size(packed,1)];
    output Real inverseDiagonal[size(start,1)-1];
    output Boolean ok;
  protected
    Integer first;
    Integer diagonal;
    Real inverse;
  algorithm
    lower := packed;
    inverseDiagonal := zeros(size(start,1)-1);
    ok := false;
    for i in size(start,1)-1:-1:1 loop
      first := start[i];
      diagonal := start[i+1]-1;
      if not (lower[diagonal] > minimumPivot and lower[diagonal] < maximumPivot) then
        return;
      end if;
      inverse := 1/lower[diagonal];
      inverseDiagonal[i] := inverse;
      lower := eliminateRow(lower,start,column,first,diagonal,inverse);
    end for;
    ok := true;
  end factorWithPivotWindow;

public
  function solveFactored "Reuse the factors for a new right-hand side"
    input Real lower[:];
    input Real rhs[:];
    input Real inverseDiagonal[size(rhs,1)];
    input Integer start[size(rhs,1)+1];
    input Integer column[size(lower,1)];
    output Real solution[size(rhs,1)];
  protected
    Integer slot;
    Integer diagonal;
    Integer j;
    Real entry;
    Real lanes[4];
    Real dotProduct;
  algorithm
    solution := rhs;
    for i in size(rhs,1):-1:1 loop
      entry := solution[i];
      if entry <> 0 then
        slot := start[i];
        diagonal := start[i+1]-1;
        while slot < diagonal loop
          j := column[slot];
          solution[j] := solution[j]-lower[slot]*entry;
          slot := slot+1;
        end while;
      end if;
    end for;
    solution := solution .* inverseDiagonal;
    for i in 1:size(rhs,1) loop
      slot := start[i];
      diagonal := start[i+1]-1;
      lanes := zeros(4);
      while slot+3 < diagonal loop
        for lane in 1:4 loop
          lanes[lane] := lanes[lane]+lower[slot+lane-1]*solution[column[slot+lane-1]];
        end for;
        slot := slot+4;
      end while;
      dotProduct := (lanes[1]+lanes[3])+(lanes[2]+lanes[4]);
      while slot < diagonal loop
        dotProduct := dotProduct+lower[slot]*solution[column[slot]];
        slot := slot+1;
      end while;
      solution[i] := solution[i]-dotProduct;
    end for;
  end solveFactored;

  function solve "Factor and solve one right-hand side"
    input Real packed[:];
    input Real rhs[:];
    input Integer start[size(rhs,1)+1];
    input Integer column[size(packed,1)];
    output Real solution[size(rhs,1)];
    output Boolean ok;
  protected
    Real lower[size(packed,1)];
    Real inverseDiagonal[size(rhs,1)];
  algorithm
    (lower,inverseDiagonal,ok) := factor(packed,start,column);
    solution := if ok then solveFactored(lower,rhs,inverseDiagonal,start,column) else zeros(size(rhs,1));
  end solve;

  partial function SolveChecked "Packed ancestry solve with an asserted pivot check"
    input Real packed[:];
    input Real rhs[:];
    input Integer start[size(rhs,1)+1];
    input Integer column[size(packed,1)];
    output Real solution[size(rhs,1)];
  end SolveChecked;

  function solveChecked "Solve one right-hand side after checking the pivots"
    extends SolveChecked;
  protected
    Boolean accepted;
  algorithm
    (solution,accepted) := solve(packed,rhs,start,column);
    assert(accepted,"Tree matrix factorization failed");
  end solveChecked;
  annotation(Documentation(info="<html>
<p>Number the root first with parent zero and assign parents before children.
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.TreeLDL.packLower\">packLower</a>
stores only the diagonal and ancestor entries. Check that omitted entries are zero
before packing. Elimination proceeds from the leaves toward the root.</p>
</html>"));
end TreeLDL;
