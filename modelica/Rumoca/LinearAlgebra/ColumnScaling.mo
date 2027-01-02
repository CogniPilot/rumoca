// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package ColumnScaling "Scale small rows and columns according to absolute error bounds"
  import C = Rumoca.LinearAlgebra.ColumnOperations;
  import T = Rumoca.LinearAlgebra.Transformations;
  import QR = Rumoca.LinearAlgebra.ColumnQR;

  function largestColumn "Largest Euclidean norm of any column"
    input Real A[:,:];
    output Real largest;
  algorithm
    largest := 0.0;
    for j in 1:size(A,2) loop
      largest := max(largest,C.normFrom(A[:,j],1));
    end for;
  end largestColumn;

  function largestInRow "Largest entry magnitude in one row"
    input Real A[:,:];
    input Integer row;
    output Real largest;
  algorithm
    largest := 0.0;
    for j in 1:size(A,2) loop
      largest := max(largest,abs(A[row,j]));
    end for;
  end largestInRow;

  function hasLowLines "Whether any row or column is small relative to the largest column"
    input Real A[:,:];
    output Boolean low;
  protected
    Real whole = largestColumn(A);
  algorithm
    low := false;
    for i in 1:size(A,1) loop
      if T.lowLine(largestInRow(A,i),whole) then
        low := true;
        break;
      end if;
    end for;
    if not low then
      for j in 1:size(A,2) loop
        if T.lowLine(C.normFrom(A[:,j],1),whole) then
          low := true;
          break;
        end if;
      end for;
    end if;
  end hasLowLines;

  function weights "Choose row multipliers and column threshold fractions from current evidence"
    input Real A[:,:];
    input Real errors[size(A,1),size(A,2)] "Absolute error bounds, infinite where unproven";
    input Real roundingUnit;
    output Real raised[size(A,1)];
    output Real shares[size(A,2)];
    output Real weighted[size(A,1),size(A,2)];
    output Boolean changed;
  protected
    Integer m = size(A,1);
    Integer n = size(A,2);
    Real whole;
    Real magnitude;
    Real own;
  algorithm
    raised := fill(1.0,m);
    shares := fill(1.0,n);
    changed := false;
    // Reuse the bounds buffer until each column's scaled uncertainty is known.
    weighted := errors;
    for j in 1:n loop
      for i in 1:m loop
        weighted[i,j] := T.normalize(weighted[i,j],roundingUnit);
      end for;
    end for;
    whole := largestColumn(A);
    for i in 1:m loop
      magnitude := largestInRow(A,i);
      own := max(magnitude,largestInRow(weighted,i));
      if T.lowLine(magnitude,whole) and own < whole then
        raised[i] := T.lineScale(own,whole,true);
        changed := changed or raised[i] <> 1.0;
        for j in 1:n loop
          weighted[i,j] := T.scaleEntry(weighted[i,j],raised[i]);
        end for;
      end if;
    end for;
    for j in 1:n loop
      shares[j] := C.normFrom(weighted[:,j],1);
      for i in 1:m loop
        weighted[i,j] := T.scaleEntry(A[i,j],raised[i]);
      end for;
    end for;
    whole := largestColumn(weighted);
    for j in 1:n loop
      magnitude := C.normFrom(weighted[:,j],1);
      own := max(magnitude,shares[j]);
      shares[j] := 1.0;
      if T.lowLine(magnitude,whole) and own < whole then
        shares[j] := T.lineScale(own,whole,false);
        changed := changed or shares[j] <> 1.0;
      end if;
    end for;
  end weights;

  function correctionRhs "Apply the row multipliers to the negative residual"
    input Real residual[:];
    input Real raised[size(residual,1)];
    output Real rhs[size(residual,1)];
  algorithm
    rhs := residual;
    for i in 1:size(residual,1) loop
      rhs[i] := T.scaleEntry(-rhs[i],raised[i]);
    end for;
  end correctionRhs;

  function correctionCutoff "Absolute rank threshold for a thin decomposition"
    input Real A[:,:];
    input Real singular[min(size(A,1),size(A,2))];
    input Real epsilon = 2.220446049250313e-16;
    output Real least;
  protected
    Real largest = 0.0;
  algorithm
    for k in 1:size(singular,1) loop
      largest := max(largest,singular[k]);
    end for;
    least := T.rankThreshold(size(A,1),size(A,2),epsilon,largest);
  end correctionCutoff;

  function conditioning "Relative pivot size of a dependent block against the full stage"
    input Real A[:,:];
    input Real magnitudes[:] "Diagonal magnitudes of the pivoted QR of the selected block";
    input Real epsilon = 2.220446049250313e-16;
    output Real rcond;
    output Real singularThreshold;
  protected
    Real scale = QR.leadingPivot(A);
    Real smallest;
  algorithm
    singularThreshold := T.rankThreshold(size(A,1),size(A,2),epsilon,1.0);
    rcond := 0.0;
    if size(magnitudes,1) > 0 then
      smallest := magnitudes[1];
      for k in 2:size(magnitudes,1) loop
        smallest := min(smallest,magnitudes[k]);
      end for;
      if scale > 0.0 and T.finite(smallest) then
        rcond := T.normalize(smallest,scale);
      end if;
    end if;
  end conditioning;
  annotation(Documentation(info="<html>
<p>When rows differ in scale, use
<a href=\"modelica://Rumoca.LinearAlgebra.ColumnScaling.weights\">weights</a> to choose
row multipliers and column thresholds from error bounds. Apply the same row
multipliers to the negative residual with
<a href=\"modelica://Rumoca.LinearAlgebra.ColumnScaling.correctionRhs\">correctionRhs</a>
so the scaled system represents the same correction.</p>
</html>"));
end ColumnScaling;
