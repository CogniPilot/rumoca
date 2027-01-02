// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package ColumnQR "Pivoted Householder reflections for chart conditioning and rank tests"
  import T = Rumoca.LinearAlgebra.Transformations;
  import C = Rumoca.LinearAlgebra.ColumnOperations;

protected
  function updatePeaks "Largest magnitude in each of eight independent lanes"
    input Real previous[8];
    input Real entries[8];
    output Real peaks[8];
  algorithm
    peaks := previous;
    for i in 1:8 loop
      if T.preferPivot(entries[i],peaks[i],false) then
        peaks[i] := abs(entries[i]);
      end if;
    end for;
  end updatePeaks;

  function columnPeak "Largest magnitude in the active suffix"
    input Real column[:];
    input Integer start;
    output Real peak;
  protected
    Real peaks[8];
    Integer offset;
    Integer blocks;
  algorithm
    peak := 0.0;
    if start >= 1 and start <= size(column,1) then
      peaks := fill(0.0,8);
      blocks := div(size(column,1) - start + 1,8);
      for k in 1:blocks loop
        offset := start - 1 + (k-1)*8;
        peaks := updatePeaks(peaks,column[offset+1:offset+8]);
      end for;
      for i in 1:8 loop
        if T.preferPivot(peaks[i],peak,false) then
          peak := peaks[i];
        end if;
      end for;
      for i in start + blocks*8:size(column,1) loop
        if T.preferPivot(column[i],peak,false) then
          peak := abs(column[i]);
        end if;
      end for;
    end if;
  end columnPeak;

  function choosePivot "Use saved maxima for the leading columns and scan any wide tail"
    input Real A[:,:];
    input Integer first;
    input Real peaks[:];
    output Integer pivot;
  protected
    Real largest;
    Real candidate;
  algorithm
    pivot := first;
    largest := A[first,first];
    for j in first:size(A,2) loop
      candidate := if j <= size(peaks,1) then peaks[j] else columnPeak(A[:,j],first);
      if T.preferPivot(candidate,largest,false) then
        largest := candidate;
        pivot := j;
      end if;
    end for;
  end choosePivot;

public
  function pivotColumn "First largest absolute entry of the active submatrix in column order"
    input Real A[:,:];
    input Integer first;
    output Integer pivot;
  protected
    Real largest;
    Real candidate;
  algorithm
    pivot := 0;
    if first >= 1 and first <= min(size(A,1),size(A,2)) then
      pivot := first;
      largest := A[first,first];
      for j in first:size(A,2) loop
        candidate := columnPeak(A[:,j],first);
        if T.preferPivot(candidate,largest,false) then
          largest := candidate;
          pivot := j;
        end if;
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
    Integer steps = min(m,n);
    Real swap;
    Real axis[2];
    Real unit;
    Real coefficients[2];
  algorithm
    work := A;
    // The uncomputed suffix of the diagonal stores the active column maxima.
    magnitudes := fill(0.0,steps);
    for j in 1:steps loop
      magnitudes[j] := columnPeak(work[:,j],1);
    end for;
    for k in 1:steps loop
      pivot := choosePivot(work,k,magnitudes);
      if pivot <> k then
        for i in 1:m loop
          swap := work[i,k];
          work[i,k] := work[i,pivot];
          work[i,pivot] := swap;
        end for;
        // Only the column moved out of position k is still active.
        if pivot <= steps then
          magnitudes[pivot] := magnitudes[k];
        end if;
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
      end if;
      for j in k+1:n loop
        coefficients := {0.0,1.0};
        if axis[2] <> 0 then
          coefficients := T.reflector(axis[1],C.dotFrom(work[:,k],work[:,j],k));
          for i in k:m loop
            work[i,j] := T.reflect(work[i,j],work[i,k],coefficients);
          end for;
        end if;
        // A zero projection only changes the sign. Keep the peak unless
        // the retired row could have supplied it, including ties.
        if j <= steps then
          magnitudes[j] := if coefficients[1] <> 0.0 or
            (magnitudes[j] > 0.0 and abs(work[k,j]) >= magnitudes[j])
            then columnPeak(work[:,j],k+1) else magnitudes[j];
        end if;
      end for;
    end for;
  end pivots;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.LinearAlgebra.ColumnQR.leadingPivot\">leadingPivot</a>
when only the first pivot magnitude is needed.
<a href=\"modelica://Rumoca.LinearAlgebra.ColumnQR.pivots\">pivots</a> also returns
later diagonal magnitudes and a workspace containing Householder reflection axes. A
numerical rank decision needs a scale and threshold.</p>
</html>"));
end ColumnQR;
