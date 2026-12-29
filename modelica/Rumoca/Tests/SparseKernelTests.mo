// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model SparseKernelTests "Compressed LU with fill, exact cancellation and two panels"
  function check
    import LU = Rumoca.LinearAlgebra.Sparse.LU;
    import P = Rumoca.LinearAlgebra.Sparse.LU.Panels;
    input Real x;
    output Boolean ok;
  protected
    Integer ptr[6] = {1,4,7,8,9,10};
    Integer index[9] = {1,2,5,1,2,5,3,4,1};
    Integer order[5] = {1,2,3,4,5};
    Real values[9] = {4,x,x,x,5,1,1,1,1};
    Integer pivots[5], first[6], lower[5], rows[12], shortRows[1];
    Real diagonal[5], entries[12], shortEntries[1], a[5], b[5];
    Boolean accepted, exhausted;
  algorithm
    // The edge to row five cancels in column two. Column one must still
    // supply the path to the only remaining pivot in the second panel.
    (pivots,diagonal,first,lower,rows,entries,accepted,exhausted) :=
       P.factor(ptr,index,values,order,zeros(12));
    ok := accepted and not exhausted and LU.shiftedEntry(true,0.5,x) == 0
       and LU.shiftedEntry(false,0.5,x) == -1;
    if ok then
      a := P.substitute(pivots,diagonal,first,lower,rows,entries,{11,12,3,4,4});
      b := P.substitute(pivots,diagonal,first,lower,rows,entries,{3,-3,0,2,1});
      ok := pivots[5] == 5 and max(abs(a-{1,2,3,4,3})) < 1e-12
         and max(abs(b-{1,-1,0,2,1})) < 1e-12;
    end if;
    (pivots,diagonal,first,lower,shortRows,shortEntries,accepted,exhausted) :=
       P.factor(ptr,index,values,order,zeros(1));
    ok := ok and not accepted and exhausted;
    values[9] := 0.0;
    (pivots,diagonal,first,lower,rows,entries,accepted,exhausted) :=
       P.factor(ptr,index,values,order,zeros(12));
    ok := ok and not accepted and not exhausted;
  end check;

  parameter Real x = 2.0;
  Boolean sparseOK = check(x);
equation
  assert(sparseOK, "Panel cancellation, repeated solves, insufficient storage and singularity");
end SparseKernelTests;
