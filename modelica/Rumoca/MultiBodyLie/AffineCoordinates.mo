// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package AffineCoordinates "Reduced coordinates for mechanically coupled joints"
  function validPackedProjection "Check the imported mapping of every packed inertia entry"
    input Integer sourceRow[:];
    input Integer sourceColumn[size(sourceRow,1)];
    input Integer coordinate[:] "Independent coordinate for each physical coordinate";
    input Integer targetStart[:];
    input Integer targetColumn[:];
    input Integer slot[size(sourceColumn,1)] "Packed destination for each physical inertia entry";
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
    for source in 1:size(sourceColumn,1) loop
      i := sourceRow[source];
      j := sourceColumn[source];
      if j < 1 or i < j or i > size(coordinate,1) then
        return;
      end if;
      row := max(coordinate[i],coordinate[j]);
      columnIndex := min(coordinate[i],coordinate[j]);
      if columnIndex < 1 or row >= size(targetStart,1) then
        return;
      end if;
      target := slot[source];
      if target < targetStart[row] or target >= targetStart[row+1]
          or target < 1 or target > size(targetColumn,1) then
        return;
      end if;
      if targetColumn[target] <> columnIndex
          or multiplicity[source] <> (if i <> j and row == columnIndex then 2 else 1) then
        return;
      end if;
    end for;
    valid := true;
  end validPackedProjection;

  function projectPackedDynamics "Project the packed inertia and generalized efforts to independent coordinates"
    input Real matrix[:];
    input Real fullEffort[:];
    input Integer sourceRow[size(matrix,1)];
    input Integer sourceColumn[size(matrix,1)];
    input Integer coordinate[size(fullEffort,1)] "Independent coordinate for each physical coordinate";
    input Real scale[size(fullEffort,1)] "Physical speed per unit independent speed";
    input Integer slot[size(matrix,1)];
    input Real multiplicity[size(matrix,1)];
    input Integer dofs;
    input Integer entries;
    output Real packed[entries];
    output Real rhs[dofs];
  protected
    Real entry;
  algorithm
    packed := zeros(entries);
    rhs := zeros(dofs);
    for i in 1:size(fullEffort,1) loop
      rhs[coordinate[i]] := rhs[coordinate[i]] + scale[i]*fullEffort[i];
    end for;
    for source in 1:size(matrix,1) loop
      entry := scale[sourceRow[source]]*matrix[source]*scale[sourceColumn[source]];
      packed[slot[source]] := packed[slot[source]] + multiplicity[source]*entry;
    end for;
  end projectPackedDynamics;

  annotation(Documentation(info="<html>
<p>Define each physical joint as a scaled independent joint plus a fixed
offset. The same scale maps independent speeds to physical speeds. This
package projects generalized effort with the transpose of that map and
forms the reduced inertia C<sup>T</sup> M C directly in packed storage.
Validate the index map once before reusing it with changing mass or effort.
A physical off-diagonal term contributes twice when both coordinates map
to the same independent coordinate.</p>
</html>"));
end AffineCoordinates;
