// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model SparsePivotGrowthTests "Periodic unit coefficients with large growth in natural order"
  function check
    import Rumoca.LinearAlgebra.Sparse.LU;
    import Rumoca.LinearAlgebra.Sparse.Ordering;
    input Integer n;
    input Real magnitude;
    output Real error;
  protected
    Integer ptr[n+1], index[7*n], order[n], pivots[n], first[n+1], lower[n];
    Integer rows[162*n];
    Real diagonal[n], entries[162*n], expected[n], rhs[n], x[n];
    Integer row, next;
    Boolean ok;
  algorithm
    ptr := fill(1,n+1);
    index := fill(0,7*n);
    expected := zeros(n);
    rhs := zeros(n);
    next := 1;
    for j in 1:n loop
      expected[j] := if 2*div(j,2) == j then -magnitude else magnitude;
      // The six nearest successors and the 27th, in ascending CSC order.
      for part in 1:2 loop
        for k in 1:7 loop
          row := j+(if k == 7 then 27 else k);
          if (row > n) == (part == 1) then
            if row > n then
              row := row-n;
            end if;
            index[next] := row;
            next := next+1;
            rhs[row] := rhs[row]+expected[j];
          end if;
        end for;
      end for;
      ptr[j+1] := next;
    end for;
    order := Ordering.reduceProfile(ptr,index);
    // Folding bounds both bandwidths by 54, with at most 54 extra
    // superdiagonals from partial pivoting.
    (pivots,diagonal,first,lower,rows,entries,ok) :=
        LU.factor(ptr,index,ones(7*n),162*n,order);
    error := 1.0;
    if ok then
      x := LU.solve(order,pivots,diagonal,first,lower,rows,entries,rhs);
      error := max(abs(x-expected));
    end if;
  end check;

  Real error = check(513,1.0+time);
equation
  assert(error < 1e-12, "Sparse LU lost accuracy on a periodic stencil with unit coefficients");
end SparsePivotGrowthTests;
