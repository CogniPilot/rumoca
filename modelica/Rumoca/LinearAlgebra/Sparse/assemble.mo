// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function assemble "Values of a CSC matrix summed from triplets through an assembly map"
  input Integer nnz "Number of stored entries";
  input Integer slot[:] "Stored entry of each triplet, from assemblyMap";
  input Real tripletValues[size(slot, 1)] "Value of each triplet";
  output Real values[nnz] "Sum of the triplet values landing in each entry";
protected
  Integer s;
algorithm
  values := zeros(nnz);
  for t in 1:size(slot, 1) loop
    s := slot[t];
    if s >= 1 and s <= nnz then
      values[s] := values[s] + tripletValues[t];
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Adds each triplet value into the stored entry
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.assemblyMap\">assemblyMap</a>
found for it. Repeated positions are summed in triplet order; a triplet with
slot 0 (outside the pattern) is skipped, so check the map's
<code>valid</code> flag once.</p>
<pre>Sparse.assemble(3, {1, 3, 1}, {2.0, 5.0, 0.5})  // {2.5, 0, 5}</pre>
</html>"));
end assemble;
