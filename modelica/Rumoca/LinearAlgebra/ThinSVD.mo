// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package ThinSVD "One-sided Jacobi decomposition with a separate rank policy for solves"
  import C = Rumoca.LinearAlgebra.ColumnOperations;
  import T = Rumoca.LinearAlgebra.Transformations;

  function normalSquare "A squared norm that retains the precision of a normal binary64 value"
    input Real square;
    output Boolean normal;
  algorithm
    normal := square >= 2.2250738585072014e-308 and T.finite(square);
  end normalSquare;

  function normFromSquare "Rescale only when direct squaring loses range"
    input Real column[:];
    input Real square "Sum of squares from the latest update of this column";
    output Real length;
  algorithm
    if normalSquare(square) then
      length := sqrt(square);
    else
      length := 0.0;
      for i in 1:size(column,1) loop
        length := T.extendNorm(length,column[i]);
      end for;
    end if;
  end normFromSquare;

  function columnNorm "Euclidean length of a column"
    input Real column[:];
    output Real length;
  algorithm
    length := normFromSquare(column,C.dotFrom(column,column,1));
  end columnNorm;

  function rotation "Rotate from the two-column Gram matrix, scaling the pair together if needed"
    input Real a[:];
    input Real b[size(a,1)];
    input Real alpha;
    input Real beta;
    input Real tolerance;
    output Real pair[2];
  protected
    Real gram[3];
    Real scale;
  algorithm
    if normalSquare(alpha) and normalSquare(beta) then
      gram := {alpha,beta,C.dotFrom(a,b,1)};
    else
      scale := 0.0;
      for i in 1:size(a,1) loop
        scale := max(scale,max(abs(a[i]),abs(b[i])));
      end for;
      gram := fill(0.0,3);
      if scale > 0 then
        for i in 1:size(a,1) loop
          gram := T.gramStep(gram,{a[i],b[i]},scale);
        end for;
      end if;
    end if;
    pair := T.jacobiRotation(gram[1],gram[2],gram[3],tolerance);
  end rotation;

  function sweepScale "Keep rotations of a near-null column away from the subnormal floor"
    input Real A[:,:];
    input Real squares[size(A,2)];
    input Real epsilon;
    output Real scale;
  protected
    Real largest = 0.0;
  algorithm
    scale := 1.0;
    for j in 1:size(A,2) loop
      largest := max(largest,squares[j]);
    end for;
    // Below epsilon a normal sine can still leave the smallest nonzero
    // entry unchanged. Recover the magnitude even if every square vanished.
    if largest < epsilon*epsilon then
      largest := 0.0;
      for j in 1:size(A,2) loop
        largest := max(largest,normFromSquare(A[:,j],squares[j]));
      end for;
      if largest > 0 then
        scale := T.lineScale(max(largest,2.2250738585072014e-308),1.0,true);
      end if;
    end if;
  end sweepScale;

  function columnSuccessors "Next column in the same component of the row support, or zero"
    input Real A[:,:];
    output Integer next[size(A,2)];
  protected
    Integer n = size(A,2);
    Integer remaining = n;
    Integer leader;
    Integer root;
  algorithm
    // Join all columns touching a row. Each parent is a smaller index,
    // so even a full chain reaches the component minimum in at most n hops.
    next := fill(0,n);
    for j in 1:n loop
      next[j] := j;
    end for;
    for i in 1:size(A,1) loop
      if remaining <= 1 then
        break;
      end if;
      leader := 0;
      for j in 1:n loop
        if A[i,j] <> 0.0 then
          root := j;
          for hop in 1:n loop
            if next[root] == root then
              break;
            end if;
            next[root] := next[next[root]];
            root := next[root];
          end for;
          if leader == 0 then
            leader := root;
          elseif leader <> root then
            next[max(leader,root)] := min(leader,root);
            leader := min(leader,root);
            remaining := remaining - 1;
          end if;
        end if;
      end for;
    end for;
    // Parents precede their children. Flatten the forest in one forward
    // pass, then prepend each member to its root's list in reverse order.
    for j in 1:n loop
      next[j] := next[next[j]];
    end for;
    for j in n:-1:1 loop
      root := next[j];
      if root < j then
        next[j] := if next[root] == root then 0 else next[root];
        next[root] := j;
      elseif root == j then
        next[j] := 0;
      end if;
    end for;
  end columnSuccessors;

protected
  function orthogonalize "Sweep each independent block in column order until all pairs are orthogonal"
    input Real A[:,:];
    input Real rows[:,size(A,2)];
    input Real squares[size(A,2)];
    input Real tolerance;
    output Real U[size(A,1),size(A,2)];
    output Real transformed[size(rows,1),size(A,2)];
    output Real s[size(A,2)];
    output Boolean accepted;
  protected
    Integer m = size(A,1);
    Integer n = size(A,2);
    Real angle[2];
    Real pair[2];
    Integer next[size(A,2)];
    Integer q;
    Boolean changed;
  algorithm
    U := A;
    transformed := rows;
    s := squares;
    // Rotations can mix rows within a connected component only. Visiting
    // its successors in order omits exactly disjoint pairs across components.
    next := columnSuccessors(U);
    // During the sweeps s caches squared lengths. Only changed columns
    // need a fresh inner product. A sweep with no rotations proves convergence.
    accepted := false;
    for sweep in 1:64 loop
      changed := false;
      for p in 1:n loop
        q := next[p];
        for pairIndex in p+1:n loop
          if q == 0 then
            break;
          end if;
          angle := rotation(U[:,p],U[:,q],s[p],s[q],tolerance);
          if angle[2] <> 0 then
            for i in 1:m loop
              pair := T.rotatePair({U[i,p],U[i,q]},angle);
              U[i,p] := pair[1];
              U[i,q] := pair[2];
            end for;
            for i in 1:size(rows,1) loop
              pair := T.rotatePair({transformed[i,p],transformed[i,q]},angle);
              transformed[i,p] := pair[1];
              transformed[i,q] := pair[2];
            end for;
            s[p] := C.dotFrom(U[:,p],U[:,p],1);
            s[q] := C.dotFrom(U[:,q],U[:,q],1);
            changed := true;
          end if;
          q := next[q];
        end for;
      end for;
      if not changed then
        accepted := true;
        break;
      end if;
    end for;
  end orthogonalize;

public
  function factorWithRows "Factor A = U diag(s) Vᵀ and apply V to the supplied rows"
    input Real A[:,:];
    input Real rows[:,size(A,2)];
    input Real epsilon = 2.220446049250313e-16 "Machine epsilon of the evaluation format";
    output Real U[size(A,1),size(A,2)];
    output Real transformed[size(rows,1),size(A,2)] "rows * V";
    output Real s[size(A,2)] "Singular values in rotation order";
    output Boolean accepted "False for a wide matrix, a non-finite value or failed convergence";
  protected
    Integer m = size(A,1);
    Integer n = size(A,2);
    Real scale;
    Real length;
  algorithm
    U := A;
    transformed := rows;
    s := fill(0.0,n);
    accepted := m >= n and epsilon > 0 and epsilon < 1;
    for j in 1:n loop
      s[j] := C.dotFrom(U[:,j],U[:,j],1);
      // A finite sum of squares certifies every input. A non-finite sum
      // may also be overflow from finite entries, handled by scaled norms.
      if not T.finite(s[j]) then
        for i in 1:m loop
          accepted := accepted and T.finite(U[i,j]);
        end for;
      end if;
    end for;
    if accepted then
      scale := sweepScale(U,s,epsilon);
      if scale > 1 then
        for j in 1:n loop
          for i in 1:m loop
            U[i,j] := T.scaleEntry(U[i,j],scale);
          end for;
          s[j] := C.dotFrom(U[:,j],U[:,j],1);
        end for;
      end if;
      (U,transformed,s,accepted) := orthogonalize(U,transformed,s,epsilon*sqrt(m));
      for j in 1:n loop
        for i in 1:size(rows,1) loop
          accepted := accepted and T.finite(transformed[i,j]);
        end for;
        length := normFromSquare(U[:,j],s[j]);
        s[j] := T.normalize(length,scale);
        if not T.finite(s[j]) then
          accepted := false;
        elseif s[j] <> 0 then
          for i in 1:m loop
            U[i,j] := T.normalize(U[i,j],length);
          end for;
        elseif length <> 0 then
          // Restoring the original units rounded this singular value to
          // zero. Leave its missing direction for direction() to complete.
          for i in 1:m loop
            U[i,j] := 0.0;
          end for;
        end if;
      end for;
    end if;
  end factorWithRows;

  function factorTall "Factor A = U diag(s) Vᵀ for a tall or square matrix"
    input Real A[:,:];
    input Real epsilon = 2.220446049250313e-16 "Machine epsilon of the evaluation format";
    output Real U[size(A,1),size(A,2)];
    output Real V[size(A,2),size(A,2)];
    output Real s[size(A,2)] "Singular values in rotation order";
    output Boolean accepted;
  algorithm
    U := A;
    V := fill(0.0,size(A,2),size(A,2));
    for j in 1:size(A,2) loop
      V[j,j] := 1.0;
    end for;
    (U,V,s,accepted) := factorWithRows(U,V,epsilon);
  end factorTall;

  function factor "Store only min(m,n) directions, using the shorter side for Jacobi rotations"
    input Real A[:,:];
    input Real epsilon = 2.220446049250313e-16;
    output Real U[size(A,1),min(size(A,1),size(A,2))];
    output Real V[size(A,2),min(size(A,1),size(A,2))];
    output Real s[min(size(A,1),size(A,2))];
    output Boolean accepted;
  algorithm
    if size(A,2) > size(A,1) then
      (V,U,s,accepted) := factorTall(transpose(A),epsilon);
    else
      (U,V,s,accepted) := factorTall(A,epsilon);
    end if;
  end factor;

  function solve "Minimum-norm correction using only singular values strictly above cutoff"
    input Real U[:,:];
    input Real V[:,size(U,2)];
    input Real s[size(U,2)];
    input Real rhs[size(U,1)];
    input Real cutoff;
    output Real result[size(V,1)];
    output Boolean accepted;
  protected
    Real projections[size(U,2)];
  algorithm
    projections := fill(0.0,size(U,2));
    for j in 1:size(U,2) loop
      projections[j] := C.dotFrom(U[:,j],rhs,1);
    end for;
    (result,accepted) := solveProjected(V,s,projections,cutoff);
  end solve;

  function solveProjected "Apply the right singular directions to the projected right-hand side"
    input Real V[:,:];
    input Real s[size(V,2)];
    input Real projections[size(V,2)] "Uᵀ rhs";
    input Real cutoff;
    output Real result[size(V,1)];
    output Boolean accepted;
  protected
    Real weight;
  algorithm
    result := fill(0.0,size(V,1));
    accepted := T.finite(cutoff) and cutoff >= 0.0;
    if accepted then
      for j in 1:size(V,2) loop
        weight := T.inverseWeight(projections[j],s[j],cutoff);
        if weight <> 0.0 then
          for i in 1:size(V,1) loop
            result[i] := T.accumulate(result[i],weight,V[i,j]);
          end for;
        end if;
      end for;
    end if;
  end solveProjected;

  function weakest "Column of the first smallest singular value, or zero for an empty factor"
    input Real s[:];
    output Integer index;
  algorithm
    index := 0;
    if size(s,1) > 0 then
      index := 1;
      for j in 2:size(s,1) loop
        if s[j] < s[index] then
          index := j;
        end if;
      end for;
    end if;
  end weakest;

protected
  function complement "Remove the other singular directions, with a second pass for roundoff"
    input Real vector[:];
    input Real basis[size(vector,1),:];
    input Integer index;
    output Real result[size(vector,1)];
  protected
    Real projection;
  algorithm
    result := vector;
    for pass in 1:2 loop
      for j in 1:size(basis,2) loop
        if j <> index then
          projection := C.dotFrom(basis[:,j],result,1);
          for i in 1:size(vector,1) loop
            result[i] := T.eliminate(result[i],projection,basis[i,j]);
          end for;
        end if;
      end for;
    end for;
  end complement;

public
  function direction "Complete a missing or dependent singular direction for a diagnostic"
    input Real basis[:,:] "Left or right factor";
    input Integer index;
    output Real result[size(basis,1)];
  protected
    Integer m = size(basis,1);
    Integer n = size(basis,2);
    Integer pivot;
    Real probe[size(basis,1)];
    Real leverage;
    Real best;
    Real length;
  algorithm
    result := fill(0.0,m);
    probe := fill(0.0,m);
    for i in 1:m loop
      result[i] := basis[i,index];
      probe[i] := result[i];
    end for;
    // Normalizing a subnormal residual can produce a unit vector entirely
    // in the span of the other columns. Test its independent component.
    probe := complement(probe,basis,index);
    if m > 0 and columnNorm(probe) <= T.rankThreshold(m,n,2.220446049250313e-16,1.0) then
      // Use the coordinate with the largest component outside that span.
      best := 1.7976931348623157e308;
      pivot := 1;
      for i in 1:m loop
        leverage := 0.0;
        for j in 1:n loop
          if j <> index then
            leverage := T.accumulate(leverage,basis[i,j],basis[i,j]);
          end if;
        end for;
        if leverage < best then
          best := leverage;
          pivot := i;
        end if;
      end for;
      result := fill(0.0,m);
      result[pivot] := 1.0;
      result := complement(result,basis,index);
      length := columnNorm(result);
      if length > 0 then
        for i in 1:m loop
          result[i] := T.normalize(result[i],length);
        end for;
      end if;
    end if;
  end direction;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.LinearAlgebra.ThinSVD.factor\">factor</a> to retain the
smaller of the row and column counts as the number of singular directions. Check
<code>accepted</code> and keep each singular value paired with its columns of U and V.
<a href=\"modelica://Rumoca.LinearAlgebra.ThinSVD.solve\">solve</a> uses only values
strictly above the supplied cutoff for the minimum-norm correction.</p>
</html>"));
end ThinSVD;
