// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Cholesky;
function analyze "Factor pattern, entry map and elimination schedule of a symmetric pattern"
  input Integer colPtr[:] "Column starts of the lower triangle";
  input Integer rowIdx[:] "Row of each stored entry, at least its column";
  input Integer lnz "Stored entries of L, from nonzeroCount";
  input Integer nOps "Schedule length, from operationCount";
  output Integer lColPtr[size(colPtr, 1)] "Column starts of L, diagonal first in each column";
  output Integer lRowIdx[lnz] "Row of each stored entry of L";
  output Integer aSlot[size(rowIdx, 1)] "Entry of L that each entry of A initializes";
  output Integer schedule[nOps, 4] "Elimination steps {kind, target, left, right}";
  output Boolean valid "true when the pattern is a valid lower triangle and the sizes match";
protected
  Integer n = size(colPtr, 1) - 1;
  Integer nnz = size(rowIdx, 1);
  Integer column[size(rowIdx, 1)];
  Integer fullColPtr[size(colPtr, 1)];
  Integer buffer[div((size(colPtr, 1) - 1) * size(colPtr, 1), 2)];
  Integer computedLnz;
  Integer lColumn[lnz];
  Integer tColPtr[size(colPtr, 1)];
  Integer tRowIdx[lnz];
  Integer tSource[lnz];
  Integer tColumn[lnz];
  Integer position[size(colPtr, 1) - 1];
  Integer p;
  Integer t;
  Integer j;
  Integer m;
  Integer jm;
  Integer s;
  Integer i;
algorithm
  lRowIdx := zeros(lnz);
  aSlot := zeros(nnz);
  schedule := zeros(nOps, 4);
  position := zeros(n);
  valid := Sparse.isValid(n, colPtr, rowIdx);
  column := Sparse.entryColumns(colPtr, nnz);
  for q in 1:nnz loop
    valid := valid and rowIdx[q] >= column[q];
  end for;
  (fullColPtr, buffer, computedLnz) := factorPattern(colPtr, rowIdx);
  valid := valid and computedLnz == lnz;
  lColPtr := fullColPtr;
  for q in 1:size(lRowIdx, 1) loop
    if q <= size(buffer, 1) then
      lRowIdx[q] := buffer[q];
    end if;
  end for;
  lColumn := Sparse.entryColumns(lColPtr, size(lRowIdx, 1));
  // A's pattern is part of L's and both are sorted by column, then row, so
  // one merge pass finds where each entry of A lands.
  p := 1;
  for q in 1:size(lRowIdx, 1) loop
    if p <= nnz then
      if rowIdx[p] == lRowIdx[q] and column[p] == lColumn[q] then
        aSlot[p] := q;
        p := p + 1;
      end if;
    end if;
  end for;
  valid := valid and p == nnz + 1;
  // Row j of L lists, in increasing column order, the columns m that update
  // column j; its diagonal comes last. Walking the rows in order therefore
  // emits every update of column j before column j is finished.
  (tColPtr, tRowIdx, tSource) := Sparse.transpose(n, lColPtr, lRowIdx);
  tColumn := Sparse.entryColumns(tColPtr, size(tRowIdx, 1));
  t := 0;
  for q in 1:size(tRowIdx, 1) loop
    j := tColumn[q];
    m := tRowIdx[q];
    jm := tSource[q];
    if j >= 1 and j <= n and m >= 1 and m <= j then
      if q == tColPtr[j] then
        for step in 0:n - 1 loop
          s := lColPtr[j] + step;
          if s < lColPtr[j + 1] and s >= 1 and s <= size(lRowIdx, 1) then
            i := lRowIdx[s];
            if i >= 1 and i <= n then
              position[i] := s;
            end if;
          end if;
        end for;
      end if;
      if m < j then
        // w(i, j) -= L(i, m) * w(j, m) for every row i >= j of column m
        for step in 0:n - 1 loop
          s := jm + step;
          if s < lColPtr[m + 1] and s >= 1 and s <= size(lRowIdx, 1) then
            i := lRowIdx[s];
            t := t + 1;
            if t <= nOps and i >= 1 and i <= n then
              schedule[t, :] := {1, position[i], s, jm};
            end if;
          end if;
        end for;
      else
        t := t + 1;
        if t <= nOps then
          schedule[t, :] := {2, lColPtr[j], j, 0};
        end if;
        for step in 1:n - 1 loop
          s := lColPtr[j] + step;
          if s < lColPtr[j + 1] then
            t := t + 1;
            if t <= nOps then
              schedule[t, :] := {3, s, lColPtr[j], 0};
            end if;
          end if;
        end for;
      end if;
    end if;
  end for;
  valid := valid and t == nOps;
  annotation(Documentation(info = "<html>
<p>The symbolic phase of the factorization, run once per pattern. It
returns:</p>
<ul>
<li><code>lColPtr</code>, <code>lRowIdx</code>: the pattern of
<code>L</code>, diagonal first in each column, rows increasing. The
numeric factor stores <code>D</code> on the diagonal entries and
<code>L</code> below them;</li>
<li><code>aSlot</code>: the entry of <code>L</code> that each entry of
<code>A</code> initializes;</li>
<li><code>schedule</code>: the steps of a left-looking factorization, one
row each. With <code>w</code> the values before division and
<code>l</code> the stored factor:
<ul>
<li><code>{1, target, left, right}</code>:
<code>w[target] -= l[left]*w[right]</code>;</li>
<li><code>{2, target, j, 0}</code>: pivot of column <code>j</code>, stored
at <code>target</code>;</li>
<li><code>{3, target, diagonal, 0}</code>:
<code>l[target] = w[target]/w[diagonal]</code>.</li>
</ul></li>
</ul>
<p><code>valid</code> is false when the input is not a valid lower
triangle (see the
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.UsersGuide\">UsersGuide</a>)
or when <code>lnz</code> or <code>nOps</code> differ from
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.nonzeroCount\">nonzeroCount</a>
and <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.operationCount\">operationCount</a>.
Every loop has a trip count bounded by <code>n</code>, <code>nnz</code>
and <code>lnz</code>.</p>
</html>"));
end analyze;
