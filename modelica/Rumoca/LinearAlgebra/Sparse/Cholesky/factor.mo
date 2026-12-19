// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Cholesky;
function factor "Numeric LDL' factorization on an analyzed pattern"
  input Integer n "Dimension";
  input Integer lnz "Stored entries of L";
  input Integer aSlot[:] "Entry map from analyze";
  input Integer schedule[:, 4] "Elimination schedule from analyze";
  input Real values[size(aSlot, 1)] "Values of the lower triangle of A";
  input Integer signs[n] = fill(1, n) "Expected pivot sign per column: 1, -1, or 0 for either";
  input Real pivotTolerance = 0.0 "A pivot must exceed this in its expected direction";
  input Real regularization = 0.0 "Replacement magnitude for a failing pivot; 0 reports failure instead";
  output Real factorValues[lnz] "D on the diagonal entries of L's pattern, L below them";
  output Boolean ok "true when every pivot passed or was regularized";
  output Integer regularized "Number of pivots replaced by the regularization";
protected
  Real w[lnz] "Values before division by the pivot";
  Integer kind;
  Integer target;
  Integer left;
  Integer right;
  Integer s;
  Real pivot;
  Boolean failed;
algorithm
  w := zeros(lnz);
  factorValues := zeros(lnz);
  ok := true;
  regularized := 0;
  for p in 1:size(aSlot, 1) loop
    s := aSlot[p];
    if s >= 1 and s <= lnz then
      w[s] := w[s] + values[p];
    end if;
  end for;
  for t in 1:size(schedule, 1) loop
    kind := schedule[t, 1];
    target := schedule[t, 2];
    left := schedule[t, 3];
    right := schedule[t, 4];
    if target >= 1 and target <= lnz then
      if kind == 1 then
        if left >= 1 and left <= lnz and right >= 1 and right <= lnz then
          w[target] := w[target] - factorValues[left] * w[right];
        end if;
      elseif kind == 2 then
        pivot := w[target];
        if left >= 1 and left <= n then
          // Written so that a NaN pivot fails: every comparison with NaN is false.
          failed := if signs[left] > 0 then not pivot > pivotTolerance
            elseif signs[left] < 0 then not pivot < -pivotTolerance
            else not abs(pivot) > pivotTolerance;
          if failed then
            if regularization > 0 then
              pivot := if signs[left] < 0 then -regularization else regularization;
              regularized := regularized + 1;
            else
              ok := false;
              pivot := if signs[left] < 0 then -1.0 else 1.0;
            end if;
          end if;
        end if;
        w[target] := pivot;
        factorValues[target] := pivot;
      elseif kind == 3 then
        if left >= 1 and left <= lnz then
          factorValues[target] := w[target] / w[left];
        end if;
      end if;
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Factors <code>A = L*D*transpose(L)</code> by running the schedule of
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.analyze\">analyze</a>:
a fixed number of steps, whatever the values are, with no search and no
pivoting. <code>factorValues</code> holds <code>D</code> on the diagonal
entries of the pattern and the unit lower factor below them, ready for
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.solve\">solve</a>.</p>
<h4>Pivots</h4>
<p>Column <code>j</code>'s pivot must exceed <code>pivotTolerance</code> in
the direction <code>signs[j]</code> gives: above it for 1 (the default,
a positive-definite matrix), below <code>-pivotTolerance</code> for -1 (the
constraint block of a quasi-definite KKT matrix), and away from zero for 0.
A failing pivot, NaN included, is replaced by
<code>regularization</code> with the expected sign when
<code>regularization &gt; 0</code> (the dynamic regularization of QDLDL and
faer; <code>regularized</code> counts them). Otherwise <code>ok</code>
becomes false and the pivot is replaced by 1 with the expected sign, so the
remaining steps stay finite. Do not use the result when <code>ok</code> is
false.</p>
<p>The tolerance is absolute. Scale the matrix, or choose a tolerance
relative to its largest diagonal entry, for data far from unit size.</p>
</html>"));
end factor;
