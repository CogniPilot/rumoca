// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
function updatePanel "Eliminate a pivot row from four adjacent columns with one multiplier"
  input Real row[4];
  input Real pivot[4];
  input Real multiplier;
  output Real updated[4];
algorithm
  updated := row;
  for j in 1:4 loop
    updated[j] := Rumoca.LinearAlgebra.Transformations.eliminate(row[j], pivot[j], multiplier);
  end for;
end updatePanel;
