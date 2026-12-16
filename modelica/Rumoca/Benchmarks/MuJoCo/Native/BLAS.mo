// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package BLAS "Linear algebra in MuJoCo 4.1 native reduction order"
  function dot3 "Evaluate the native fixed-length Cartesian dot product"
    input Real a[3];
    input Real b[3];
    output Real result;
  algorithm
    result := (a[1]*b[1] + a[2]*b[2]) + a[3]*b[3];
  end dot3;

  function multiply3 "Apply the native Cartesian matrix-vector product"
    input Real A[3, 3];
    input Real x[3];
    output Real y[3];
  algorithm
    for row in 1:3 loop
      y[row] := dot3(A[row, :], x);
    end for;
  end multiply3;

  function dot6 "Evaluate the native fixed-length spatial dot product"
    input Real a[6];
    input Real b[6];
    output Real result;
  algorithm
    result := ((a[1]*b[1] + a[3]*b[3]) + (a[2]*b[2] + a[4]*b[4]))
      + (a[5]*b[5] + a[6]*b[6]);
  end dot6;

  function dot "Evaluate a prefix dot product with a separately grouped tail"
    input Real a[:];
    input Real b[size(a, 1)];
    input Integer count = size(a, 1);
    output Real result;
  protected
    Real sums[1];
  algorithm
    sums := sumProducts({a .* b}, count, false);
    result := sums[1];
  end dot;

  function groupedDot "Accumulate complete groups of four products and combine pairs"
    input Real a[:];
    input Real b[size(a, 1)];
    input Integer groups "Number of complete groups of four entries";
    input Boolean startAtZero "Initialize each lane with positive zero before adding products";
    output Real result;
  protected
    Real sums[1];
  algorithm
    sums := sumProducts({a .* b}, 4*groups, startAtZero);
    result := sums[1];
  end groupedDot;

  function multiply "Multiply a dense matrix by a vector in row dot-product order"
    input Real A[:, :];
    input Real x[size(A, 2)];
    input Integer activeRows = size(A, 1) "Length of the active row prefix";
    output Real y[size(A, 1)];
  protected
    Real products[size(A, 1), size(A, 2)];
  algorithm
    products := zeros(size(A, 1), size(A, 2));
    for row in 1:size(A, 1) loop
      if row > activeRows then
        break;
      end if;
      for column in 1:size(A, 2) loop
        products[row, column] := A[row, column]*x[column];
      end for;
    end for;
    y := sumProducts(products, size(A, 2), false, activeRows = activeRows);
  end multiply;

  function residual "Subtract the reference over the active rows of a matrix-vector product"
    input Real A[:, :];
    input Real x[size(A, 2)], reference[size(A, 1)];
    input Integer activeRows = size(A, 1);
    output Real y[size(A, 1)];
  algorithm
    y := multiply(A, x, activeRows);
    for row in 1:size(A, 1) loop
      if row > activeRows then
        break;
      end if;
      y[row] := y[row] - reference[row];
    end for;
  end residual;

  function transposeMultiply "Multiply by the transpose in ascending order of nonzero vector entries"
    input Real A[:, :];
    input Real x[size(A, 1)];
    input Integer activeRows = size(A, 1);
    output Real y[size(A, 2)];
  algorithm
    y := zeros(size(A, 2));
    for row in 1:size(A, 1) loop
      if row > activeRows then
        break;
      end if;
      if x[row] <> 0 then
        for column in 1:size(A, 2) loop
          y[column] := y[column] + A[row, column]*x[row];
        end for;
      end if;
    end for;
  end transposeMultiply;

  function symmetricMultiply "Multiply a symmetric matrix stored by lower-triangle rows"
    input Real values[:] "Packed entries, ordered by column within a row";
    input Integer columns[size(values, 1)] "One-based columns, including each diagonal";
    input Integer rowEnd[:] "One-based index of the diagonal ending each row";
    input Real x[size(rowEnd, 1)];
    output Real y[size(x, 1)];
  protected
    Integer previousEnd = 0;
    Integer entry;
    Integer column;
    Real rowValue;
  algorithm
    y := zeros(size(x, 1));
    for row in 1:size(x, 1) loop
      rowValue := values[rowEnd[row]]*x[row];
      for offset in 1:size(values, 1) loop
        entry := rowEnd[row] - offset;
        if entry <= previousEnd then
          break;
        end if;
        column := columns[entry];
        rowValue := rowValue + values[entry]*x[column];
        y[column] := y[column] + values[entry]*x[row];
      end for;
      y[row] := rowValue;
      previousEnd := rowEnd[row];
    end for;
  end symmetricMultiply;

  function solveUpperUnit "Apply the inverse of the unit upper factor in packed qLD"
    input Real factor[:];
    input Integer columns[size(factor, 1)] "One-based columns";
    input Integer rowEnd[:] "One-based index of each diagonal";
    input Real rhs[size(rowEnd, 1)];
    output Real x[size(rhs, 1)];
  protected
    Integer n = size(rhs, 1);
    Integer first;
    Integer entry;
    Integer column;
  algorithm
    x := rhs;
    for row in n:-1:2 loop
      if x[row] <> 0 then
        first := rowEnd[row - 1] + 1;
        for k in 1:n loop
          entry := first + k - 1;
          if entry >= rowEnd[row] then
            break;
          end if;
          column := columns[entry];
          x[column] := x[column] - factor[entry]*x[row];
        end for;
      end if;
    end for;
  end solveUpperUnit;

  function solveLD "Apply the inverse of a packed L-transpose D L factorization"
    input Real factor[:] "Native qLD with the diagonal at the end of each row";
    input Integer columns[size(factor, 1)] "One-based columns";
    input Integer rowEnd[:] "One-based index of each diagonal";
    input Real inverseDiagonal[size(rowEnd, 1)];
    input Real rhs[size(rowEnd, 1)];
    output Real x[size(rhs, 1)];
  protected
    Integer n = size(rhs, 1);
    Integer first;
    Integer count;
    Integer entry;
    Real products[1, size(rhs, 1)];
    Real totals[1];
    Real value;
  algorithm
    x := solveUpperUnit(factor, columns, rowEnd, rhs);
    x := x .* inverseDiagonal;
    for row in 1:n loop
      first := if row > 1 then rowEnd[row - 1] + 1 else 1;
      count := rowEnd[row] - first;
      if count == 1 then
        x[row] := x[row] - factor[first]*x[columns[first]];
      elseif count == 2 then
        value := factor[first]*x[columns[first]] + factor[first + 1]*x[columns[first + 1]];
        x[row] := x[row] - value;
      elseif count > 2 then
        products := zeros(1, n);
        for k in 1:n loop
          if k > count then
            break;
          end if;
          entry := first + k - 1;
          products[1, k] := factor[entry]*x[columns[entry]];
        end for;
        totals := sumProducts(products, count, false, false);
        x[row] := x[row] - totals[1];
      end if;
    end for;
  end solveLD;

protected
  function sumProducts "Sum row prefixes with the native four-lane reduction and grouped tail"
    input Real products[:, :];
    input Integer count;
    input Boolean startAtZero;
    input Boolean groupedTail = true "Combine the tail before adding it to the lane sum";
    input Integer activeRows = size(products, 1);
    output Real sums[size(products, 1)];
  protected
    Integer groups = div(count, 4);
    Integer prefix = 4*groups;
    Real lanes[4];
    Real total;
    Real tail;
    Integer offset;
  algorithm
    sums := zeros(size(products, 1));
    for row in 1:size(products, 1) loop
      if row > activeRows then
        break;
      end if;
      lanes := zeros(4);
      for group in 1:div(size(products, 2), 4) loop
        if group > groups then
          break;
        end if;
        offset := 4*(group - 1);
        for lane in 1:4 loop
          lanes[lane] := if group == 1 and not startAtZero then products[row, lane]
            else lanes[lane] + products[row, offset + lane];
        end for;
      end for;
      total := (lanes[1] + lanes[3]) + (lanes[2] + lanes[4]);
      if prefix < count then
        tail := if groupedTail then products[row, prefix + 1] else total;
        for column in 1:size(products, 2) loop
          if column > count then
            break;
          end if;
          if column > (if groupedTail then prefix + 1 else prefix) then
            tail := tail + products[row, column];
          end if;
        end for;
        total := if groupedTail then total + tail else tail;
      end if;
      sums[row] := total;
    end for;
  end sumProducts;

  annotation(Documentation(info = "<html>
<p>These functions preserve the native MuJoCo reduction and accumulation
order. Evaluate the expressions in binary64 with separate product and
sum rounding to match the native arithmetic.</p>
<p>See <a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_util_blas.c\">dense operations</a>
and <a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_util_sparse.c\">sparse operations</a>.</p>
</html>"));
end BLAS;
