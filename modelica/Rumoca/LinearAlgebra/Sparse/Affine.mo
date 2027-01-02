// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
package Affine "Substitution through an ordered affine elimination"
  import C = Rumoca.LinearAlgebra.ColumnOperations;
  import N = Rumoca.LinearAlgebra.NewtonScaling;
  import T = Rumoca.LinearAlgebra.Transformations;

  // A partition contains each equation and each coordinate exactly once.
  // Each range starts with inclusive, one-based bounds. The interval
  // a:a-1 is empty. Each equation also carries its original pivot slot
  // (zero for a residual). A promoted equation uses the full interval.

  function pivot "Check a selected diagonal against all entries in its row"
    input Real values[:];
    input Integer selected;
    output Real diagonal;
    output Boolean valid;
    output Boolean usable;
  protected
    Real magnitude;
  algorithm
    diagonal := values[selected];
    valid := true;
    magnitude := 0.0;
    for slot in 1:size(values,1) loop
      valid := valid and T.finite(values[slot]);
      magnitude := max(magnitude,abs(values[slot]));
    end for;
    usable := valid and diagonal <> 0.0 and not T.lowLine(abs(diagonal),magnitude);
  end pivot;

  function response "Compute one row of the response to the independent tear coordinates"
    input Integer target;
    input Real diagonal;
    input Integer index[:] "Columns of the current equation in pattern order";
    input Real values[size(index,1)];
    input Integer bounds[2,:] "Support in column and coefficient for each coordinate";
    input Integer column[:] "Ordered tear indices in the union of predecessor supports";
    input Real coefficient[size(column,1)];
    input Integer tears[2,:] "Independent tear coordinates";
    output Real result[size(tears,2)] "Contributions before division by the pivot";
    output Real weights[size(column,1)] "Updated response on the supplied support";
    output Boolean accepted;
    output Boolean changed "Whether a consumer may need a new response";
  protected
    Integer j, k;
    Real value;
  algorithm
    weights := coefficient;
    result := fill(0.0,size(tears,2));
    for slot in 1:size(index,1) loop
      j := index[slot];
      if j <> target then
        for p in max(1,bounds[1,j]):min(bounds[2,j],size(column,1)) loop
          k := column[p];
          result[k] := T.eliminate(result[k],values[slot],weights[p]);
        end for;
      end if;
    end for;
    accepted := true;
    changed := false;
    for p in max(1,bounds[1,target]):min(bounds[2,target],size(column,1)) loop
      k := column[p];
      value := T.normalize(result[k],diagonal);
      accepted := accepted and T.finite(value);
      // Real equality does not distinguish signed zeros. Conservatively
      // revisit the consumers when the new coefficient is zero.
      changed := changed or value <> weights[p] or value == 0.0;
      weights[p] := value;
    end for;
  end response;

  function schur "Restrict the residual equations to the independent tear coordinates"
    input Integer tears[2,:];
    input Integer ranges[3,:] "First, last and pivot slots of each equation";
    input Integer index[:];
    input Real values[size(index,1)];
    input Integer bounds[2,size(ranges,2)];
    input Integer column[:];
    input Real coefficient[size(column,1)];
    output Real matrix[size(tears,2),size(tears,2)];
    output Boolean accepted;
  protected
    Integer row, j, k;
  algorithm
    matrix := fill(-0.0,size(tears,2),size(tears,2));
    for i in 1:size(tears,2) loop
      row := tears[1,i];
      for slot in max(1,ranges[1,row]):min(ranges[2,row],size(index,1)) loop
        j := index[slot];
        for p in max(1,bounds[1,j]):min(bounds[2,j],size(column,1)) loop
          k := column[p];
          matrix[i,k] := T.accumulate(matrix[i,k],values[slot],coefficient[p]);
        end for;
      end for;
    end for;
    accepted := true;
    for i in 1:size(tears,2) loop
      for j in 1:size(tears,2) loop
        accepted := accepted and T.finite(matrix[j,i]);
      end for;
    end for;
  end schur;

  function reduce "Substitute the causal rows, leaving the right-hand side of the Schur complement"
    input Integer causal[2,:] "Row and target coordinate in substitution order";
    input Integer tears[2,:] "Residual row and tear coordinate in reduced order";
    input Integer ranges[3,size(causal,2)+size(tears,2)] "First, last and pivot slots of each equation";
    input Integer index[:];
    input Real values[size(index,1)];
    input Real rhs[size(causal,2)+size(tears,2)];
    input Boolean newton "Scale and negate a residual instead of accepting an already scaled RHS";
    input Real scales[size(rhs,1)];
    output Real particular[size(rhs,1)];
    output Real reduced[size(tears,2)];
  protected
    Integer row, target, selected;
    Real value, diagonal;
  algorithm
    // Start with zero tears. The checked partition guarantees a nonzero
    // diagonal in each causal row and zero coefficients for future reads.
    particular := fill(0.0,size(rhs,1));
    reduced := fill(0.0,size(tears,2));
    for i in 1:size(causal,2) loop
      row := causal[1,i];
      target := causal[2,i];
      value := if newton then N.residualEntry(rhs[row],scales[row]) else rhs[row];
      selected := ranges[3,row];
      diagonal := values[selected];
      for slot in max(1,ranges[1,row]):min(selected-1,size(index,1)) loop
        value := T.eliminate(value,values[slot],particular[index[slot]]);
      end for;
      for slot in max(1,selected+1):min(ranges[2,row],size(index,1)) loop
        value := T.eliminate(value,values[slot],particular[index[slot]]);
      end for;
      particular[target] := T.normalize(value,diagonal);
    end for;
    for i in 1:size(tears,2) loop
      row := tears[1,i];
      value := if newton then N.residualEntry(rhs[row],scales[row]) else rhs[row];
      for slot in max(1,ranges[1,row]):min(ranges[2,row],size(index,1)) loop
        value := T.eliminate(value,values[slot],particular[index[slot]]);
      end for;
      reduced[i] := value;
    end for;
  end reduce;

  function recover "Add the sparse response of each causal coordinate to the solved tears"
    input Integer causal[2,:];
    input Integer tears[2,:];
    input Integer bounds[2,size(causal,2)+size(tears,2)] "Support of each coordinate";
    input Integer column[:];
    input Real coefficient[size(column,1)];
    input Real solution[size(tears,2)];
    input Real particular[size(causal,2)+size(tears,2)];
    input Boolean newton "Map the scaled correction back to physical units";
    input Real scales[size(particular,1)];
    output Real x[size(particular,1)];
    output Boolean accepted;
  protected
    Real correction;
    Integer target, base;
  algorithm
    x := particular;
    accepted := true;
    for i in 1:size(causal,2) loop
      target := causal[2,i];
      if bounds[1,target] == bounds[2,target] then
        correction := coefficient[bounds[1,target]]*solution[column[bounds[1,target]]];
      elseif bounds[2,target]-bounds[1,target]+1 == size(solution,1) then
        // A sorted union with every tear has consecutive indices 1:n.
        // Keep the sparse summation order without indirect reads.
        base := bounds[1,target]-1;
        correction := C.orderedDot(coefficient[base+1:base+size(solution,1)],solution);
      else
        correction := -0.0;
        for slot in max(1,bounds[1,target]):min(bounds[2,target],size(column,1)) loop
          correction := T.accumulate(correction,coefficient[slot],solution[column[slot]]);
        end for;
      end if;
      x[target] := x[target]+correction;
      accepted := accepted and T.finite(x[target]);
      if newton then
        x[target] := N.correctionEntry(x[target],scales[target]);
      end if;
    end for;
    for i in 1:size(tears,2) loop
      target := tears[2,i];
      x[target] := if newton then N.correctionEntry(solution[i],scales[target]) else solution[i];
      accepted := accepted and T.finite(solution[i]);
    end for;
  end recover;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Affine.reduce\">reduce</a> to
eliminate the ordered dependent equations from the right-hand side. Solve the smaller
system for the independent coordinates before calling
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Affine.recover\">recover</a> to
reconstruct the dependent ones. Keep the same coordinate partition throughout.</p>
</html>"));
end Affine;
