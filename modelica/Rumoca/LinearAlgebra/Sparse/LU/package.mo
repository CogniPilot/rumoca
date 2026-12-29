// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
package LU "Pivoted LU for a general sparse square matrix"
  annotation(Documentation(info = "<html>
<p>Use the same one-based compressed-column input as
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.isValid\">Sparse.isValid</a>.
The row permutation is chosen from the coefficients, after an optional
structural column ordering. Each factor column retains the original row
indices, so the solve can apply both permutations without copying a matrix.</p>
<p>Before elimination, the nonzero coefficients must admit a distinct row
for every column. A stored zero cannot complete that matching. A complete
matching still requires numerical pivot checks during factorization.</p>
<p>Give <code>factor</code> space for at most <code>capacity</code>
off-diagonal entries. A rejected factor has <code>ok = false</code>.
Call <code>solve</code> with successful factors for each right-hand side.
A changed coefficient requires a new factorization.</p>
</html>"));
end LU;
