// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function assemblyMap "Stored entry that each (row, column) triplet lands in"
  input Integer colPtr[:] "Column starts";
  input Integer rowIdx[:] "Row of each stored entry";
  input Integer rows[:] "Row of each triplet";
  input Integer columns[size(rows, 1)] "Column of each triplet";
  output Integer slot[size(rows, 1)] "Entry of the pattern for each triplet, 0 when it has none";
  output Boolean valid "true when every triplet lands in the pattern";
protected
  constant Integer searchSteps = 32 "Bisection steps; enough for 2^31 stored entries";
  Integer nCols = size(colPtr, 1) - 1;
  Integer nnz = size(rowIdx, 1);
  Integer lo;
  Integer hi;
  Integer mid;
  Integer found;
  Integer stored;
algorithm
  valid := true;
  for t in 1:size(rows, 1) loop
    found := 0;
    if columns[t] >= 1 and columns[t] <= nCols then
      lo := colPtr[columns[t]];
      hi := colPtr[columns[t] + 1] - 1;
      for step in 1:searchSteps loop
        if found == 0 and lo <= hi and lo >= 1 and hi <= nnz then
          mid := div(lo + hi, 2);
          stored := rowIdx[mid];
          if stored == rows[t] then
            found := mid;
          elseif stored < rows[t] then
            lo := mid + 1;
          else
            hi := mid - 1;
          end if;
        end if;
      end for;
    end if;
    slot[t] := found;
    valid := valid and found > 0;
  end for;
  annotation(Documentation(info = "<html>
<p>Model equations usually produce a matrix as triplets (row, column,
value), with the same position allowed to appear more than once. This
function finds, once, the stored entry each triplet adds into, by bisection
within the triplet's column. Afterwards
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.assemble\">assemble</a>
fills the values with one pass over the triplets (the assembly map of
<em>faer</em>).</p>
<p>A triplet outside the pattern gets slot 0 and makes <code>valid</code>
false. Each search takes at most 32 steps.</p>
<pre>Sparse.assemblyMap({1, 3, 4, 6}, {1, 2, 2, 1, 3}, {3, 1, 1}, {3, 1, 3})
  // slot = {5, 1, 4}, valid = true</pre>
</html>"));
end assemblyMap;
