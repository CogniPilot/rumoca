// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
package SymmetricProjection "Packed congruence under a scaled coordinate map"
  function validMapping "Check the imported mapping of every packed source entry"
    input Integer sourceRow[:];
    input Integer sourceColumn[size(sourceRow,1)];
    input Integer coordinate[:] "Destination column of each source row";
    input Integer targetStart[:];
    input Integer targetColumn[:];
    input Integer slot[size(sourceColumn,1)] "Packed destination for each source entry";
    input Real multiplicity[size(sourceColumn,1)] "Two when an off-diagonal entry maps to the diagonal";
    output Boolean valid;
  protected
    Integer row;
    Integer columnIndex;
    Integer target;
    Integer j;
    Integer i;
  algorithm
    valid := false;
    if size(targetStart,1) < 1 then
      return;
    end if;
    // Packed lower rows describe the CSC pattern of the transpose.
    if not isValid(size(targetStart,1)-1,targetStart,targetColumn) then
      return;
    end if;
    for k in 1:size(coordinate,1) loop
      if coordinate[k] < 1 or coordinate[k] >= size(targetStart,1) then
        return;
      end if;
    end for;
    for source in 1:size(sourceColumn,1) loop
      i := sourceRow[source];
      j := sourceColumn[source];
      if j < 1 or i < j or i > size(coordinate,1) then
        return;
      end if;
      row := max(coordinate[i],coordinate[j]);
      columnIndex := min(coordinate[i],coordinate[j]);
      target := slot[source];
      if target < targetStart[row] or target >= targetStart[row+1] then
        return;
      end if;
      if targetColumn[target] <> columnIndex
          or multiplicity[source] <> (if i <> j and row == columnIndex then 2 else 1) then
        return;
      end if;
    end for;
    valid := true;
  end validMapping;

  function project "Form Cᵀ A C and Cᵀ b for a map C with one nonzero per row"
    input Real matrix[:];
    input Real vector[:];
    input Integer sourceRow[size(matrix,1)];
    input Integer sourceColumn[size(matrix,1)];
    input Integer coordinate[size(vector,1)] "Destination column of each source row";
    input Real scale[size(vector,1)] "Nonzero coefficient in each row of the coordinate map";
    input Integer slot[size(matrix,1)];
    input Real multiplicity[size(matrix,1)];
    input Integer dimension;
    input Integer entries;
    output Real packed[entries];
    output Real rhs[dimension];
  protected
    Real entry;
  algorithm
    packed := zeros(entries);
    rhs := zeros(dimension);
    for i in 1:size(vector,1) loop
      rhs[coordinate[i]] := rhs[coordinate[i]] + scale[i]*vector[i];
    end for;
    for source in 1:size(matrix,1) loop
      entry := scale[sourceRow[source]]*matrix[source]*scale[sourceColumn[source]];
      packed[slot[source]] := packed[slot[source]] + multiplicity[source]*entry;
    end for;
  end project;

  annotation(Documentation(info="<html>
<p>Each source coordinate selects one reduced coordinate and a scale.
The transpose of this map reduces a vector. Applying the same map to
both sides of a symmetric matrix forms C<sup>T</sup> A C in packed
storage. Validate the index map once and reuse it with different values.
An off-diagonal entry contributes twice when both coordinates map
to the same reduced coordinate.</p>
</html>"));
end SymmetricProjection;
