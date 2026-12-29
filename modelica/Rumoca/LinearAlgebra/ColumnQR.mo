// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package ColumnQR "Pivoted Householder reflections for chart conditioning and rank tests"
  import T = Rumoca.LinearAlgebra.Transformations;
  import C = Rumoca.LinearAlgebra.ColumnOperations;

  function pivotColumn "First largest absolute entry of the active submatrix in column order"
    input Real A[:,:];
    input Integer first;
    output Integer pivot;
  protected
    Real largest;
  algorithm
    pivot := 0;
    if first >= 1 and first <= min(size(A,1),size(A,2)) then
      pivot := first;
      largest := A[first,first];
      for j in first:size(A,2) loop
        for i in first:size(A,1) loop
          if T.preferPivot(A[i,j],largest,false) then
            largest := A[i,j];
            pivot := j;
          end if;
        end for;
      end for;
    end if;
  end pivotColumn;

  function leadingPivot "First magnitude of R without computing the rest of the factorization"
    input Real A[:,:];
    output Real magnitude;
  algorithm
    magnitude := 0.0;
    if size(A,1) > 0 and size(A,2) > 0 then
      magnitude := C.normFrom(A[:,pivotColumn(A,1)],1);
    end if;
  end leadingPivot;

  function pivots "Magnitudes of the diagonal of R and the workspace holding the reflection axes"
    input Real A[:,:];
    output Real magnitudes[min(size(A,1),size(A,2))];
    output Real work[size(A,1),size(A,2)];
  protected
    Integer m = size(A,1);
    Integer n = size(A,2);
    Integer pivot;
    Real swap;
    Real axis[2];
    Real unit;
    Real coefficients[2];
  algorithm
    work := A;
    magnitudes := fill(0.0,min(m,n));
    for k in 1:min(m,n) loop
      pivot := pivotColumn(work,k);
      if pivot <> k then
        for i in 1:m loop
          swap := work[i,k];
          work[i,k] := work[i,pivot];
          work[i,pivot] := swap;
        end for;
      end if;
      axis := T.householder(work[k,k],C.dotFrom(work[:,k],work[:,k],k));
      magnitudes[k] := abs(axis[1]);
      if axis[2] <> 0 then
        work[k,k] := T.accumulate(work[k,k],1.0,axis[1]);
        for i in k:m loop
          work[i,k] := T.normalize(work[i,k],axis[2]);
        end for;
        unit := C.normFrom(work[:,k],k);
        for i in k:m loop
          work[i,k] := T.normalize(work[i,k],unit);
        end for;
        for j in k+1:n loop
          coefficients := T.reflector(axis[1],C.dotFrom(work[:,k],work[:,j],k));
          for i in k:m loop
            work[i,j] := T.reflect(work[i,j],work[i,k],coefficients);
          end for;
        end for;
      end if;
    end for;
  end pivots;
end ColumnQR;
