// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
function shiftedEntry "Entry of I - h J on the union of the Jacobian and identity patterns"
  input Boolean diagonal;
  input Real step;
  input Real jacobian;
  output Real coefficient;
algorithm
  coefficient := Rumoca.LinearAlgebra.Transformations.eliminate(
    if diagonal then 1.0 else 0.0, step, jacobian);
end shiftedEntry;
