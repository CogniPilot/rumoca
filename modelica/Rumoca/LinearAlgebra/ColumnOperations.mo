// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package ColumnOperations "Products and updates on column-major matrices"
  import T = Rumoca.LinearAlgebra.Transformations;

  function orderedDot "Inner product in increasing index order, including the sign of a zero first term"
    input Real a[:];
    input Real b[size(a,1)];
    output Real total;
  algorithm
    total := -0.0;
    for i in 1:size(a,1) loop
      total := T.accumulate(total,a[i],b[i]);
    end for;
  end orderedDot;

  function orderedRowDot "Reduce one row in column order without materializing a row slice"
    input Real A[:,:];
    input Real v[size(A,2)];
    input Integer row;
    output Real total;
  algorithm
    total := -0.0;
    for j in 1:size(A,2) loop
      total := T.accumulate(total,A[row,j],v[j]);
    end for;
  end orderedRowDot;

  function accumulateBlock "Update the eight partial sums using contiguous vectors"
    input Real previous[8];
    input Real a[8];
    input Real b[8];
    output Real sums[8];
  algorithm
    sums := previous;
    for lane in 1:8 loop
      sums[lane] := T.accumulate(sums[lane],a[lane],b[lane]);
    end for;
  end accumulateBlock;

protected
  function addColumnWindow "Add the same column contribution to eight independent products"
    input Real previous[8];
    input Real column[:];
    input Integer first;
    input Real weight;
    output Real sums[8];
  protected
    Real weights[8];
  algorithm
    weights := fill(weight,8);
    sums := accumulateBlock(previous,column[first:first+7],weights);
  end addColumnWindow;

public
  function orderedRowBlock "Reduce eight adjacent rows, preserving column order within each row"
    input Real A[:,:];
    input Real v[size(A,2)];
    input Integer first;
    output Real totals[8];
  algorithm
    totals := fill(-0.0,8);
    for j in 1:size(A,2) loop
      totals := addColumnWindow(totals,A[:,j],first,v[j]);
    end for;
  end orderedRowBlock;

  function dotFrom "Inner product from first through the end, preserving the eight-lane reduction order"
    input Real a[:];
    input Real b[size(a,1)];
    input Integer first = 1;
    output Real value;
  protected
    Real sums[8];
    Integer offset;
    Integer blocks;
  algorithm
    value := 0.0;
    if first >= 1 and first <= size(a,1) then
      sums := fill(0.0,8);
      blocks := div(size(a,1) - first + 1, 8);
      for blockIndex in 1:blocks loop
        offset := first - 1 + (blockIndex - 1)*8;
        sums := accumulateBlock(sums,a[offset+1:offset+8],b[offset+1:offset+8]);
      end for;
      value := T.finishDot(sums);
      for i in first + blocks*8:size(a,1) loop
        value := T.accumulate(value,a[i],b[i]);
      end for;
    end if;
  end dotFrom;

  function normFrom "Euclidean norm of the active suffix of a column"
    input Real a[:];
    input Integer first = 1;
    output Real length;
  algorithm
    length := sqrt(dotFrom(a,a,first));
  end normFrom;

  function multiply "Apply a matrix in increasing column order"
    input Real A[:,:];
    input Real v[size(A,2)];
    output Real result[size(A,1)];
  algorithm
    result := fill(0.0,size(A,1));
    for j in 1:size(A,2) loop
      for i in 1:size(A,1) loop
        result[i] := T.accumulate(result[i],A[i,j],v[j]);
      end for;
    end for;
  end multiply;

  function addOuterProduct "Accumulate a rank-one update in column order"
    input Real A[:,:];
    input Real left[size(A,1)];
    input Real right[size(A,2)];
    output Real updated[size(A,1),size(A,2)];
  algorithm
    updated := A;
    for j in 1:size(A,2) loop
      for i in 1:size(A,1) loop
        updated[i,j] := T.accumulate(updated[i,j],left[i],right[j]);
      end for;
    end for;
  end addOuterProduct;

  function normalized "Divide a column by a known nonzero norm or pivot"
    input Real column[:];
    input Real divisor;
    output Real result[size(column,1)];
  algorithm
    result := column;
    for i in 1:size(column,1) loop
      result[i] := T.normalize(result[i],divisor);
    end for;
  end normalized;

  function subtractMultiple "Subtract a multiple of a column from another column"
    input Real column[:];
    input Real factor;
    input Real direction[size(column,1)];
    output Real result[size(column,1)];
  algorithm
    result := column;
    for i in 1:size(column,1) loop
      result[i] := T.eliminate(result[i],factor,direction[i]);
    end for;
  end subtractMultiple;
  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.LinearAlgebra.ColumnOperations.orderedDot\">orderedDot</a>
for a scalar inner product in increasing index order.
<a href=\"modelica://Rumoca.LinearAlgebra.ColumnOperations.orderedRowDot\">orderedRowDot</a>
follows the same order across a matrix row without forming a separate vector. Rounding
may differ from a reduction that groups terms in parallel.</p>
</html>"));
end ColumnOperations;
