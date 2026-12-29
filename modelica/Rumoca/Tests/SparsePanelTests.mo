// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model SparsePanelTests "Resume sparse LU at a change of panel width"
  function check
    import P = Rumoca.LinearAlgebra.Sparse.LU.Panels;
    input Real shift;
    output Real error;
  protected
    Integer ptr[42], index[1681], order[41];
    Integer pivots[41], first[42], lower[41], position[41], reachEnd[41];
    Integer prefixRows[1200], rows[1640], retry;
    Real diagonal[41], prefix[1200], entries[1640], values[1681], x[41], expected[41];
    Boolean accepted;
  algorithm
    // The matrix of ones plus a positive diagonal shift has a full
    // nonzero factor with exactly 40 off-diagonal entries per column.
    ptr := fill(1,42);
    index := fill(0,1681);
    order := fill(0,41);
    values := ones(1681);
    expected := zeros(41);
    for j in 1:41 loop
      ptr[j+1] := ptr[j]+41;
      order[j] := j;
      expected[j] := if 2*div(j,2) == j then -1.0 else 1.0;
      for i in 1:41 loop
        index[ptr[j]+i-1] := i;
      end for;
      values[ptr[j]+j-1] := 1.0+shift;
    end for;
    (pivots,diagonal,first,lower,prefixRows,prefix,position,reachEnd,accepted,retry) :=
      P.advance(ptr,index,values,order,zeros(1200),fill(0,41),zeros(41),fill(1,42),
                fill(1,41),fill(0,1200),fill(0,41),fill(0,41),1,true);
    // After 20 columns, 800 committed slots exceed 16*41 for the first
    // time at a panel boundary. The remaining 400 cannot hold 16 columns.
    error := 1.0;
    if not accepted and retry == 21 and first[21] == 801 then
      rows := fill(0,1640);
      entries := zeros(1640);
      for k in 1:800 loop
        rows[k] := prefixRows[k];
        entries[k] := prefix[k];
      end for;
      (pivots,diagonal,first,lower,rows,entries,position,reachEnd,accepted,retry) :=
        P.advance(ptr,index,values,order,entries,pivots,diagonal,first,lower,
                  rows,position,reachEnd,retry,true);
      if accepted and retry == 0 and first[42] == 1641 then
        x := P.substitute(pivots,diagonal,first,lower,rows,entries,ones(41)+shift*expected);
        error := max(abs(x-expected));
      end if;
    end if;
  end check;

  Real error = check(1.0+time);
equation
  assert(error < 1e-12, "Resume from a complete prefix, including a wide panel and a partial tail");
end SparsePanelTests;
