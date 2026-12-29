// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
function reduceAugmented "Gauss-Jordan elimination on a transposed augmented matrix with one or more right-hand sides"
  import T = Rumoca.LinearAlgebra.Transformations;
  input Real augmented[:,:] "Each column stores one equation, followed by its right-hand sides";
  output Real reduced[size(augmented,1),size(augmented,2)];
  output Boolean accepted "Use the trailing solution rows only if true";
protected
  Integer width = size(augmented,1);
  Integer n = size(augmented,2);
  Integer pivot;
  Real diagonal;
  Real swap;
  Real factor;
algorithm
  reduced := augmented;
  accepted := width > n;
  if accepted then
    accepted := StructuralRank.packed(reduced,0);
  end if;
  if accepted then
    for k in 1:n loop
      pivot := k;
      diagonal := reduced[k,k];
      for i in k:n loop
        if not T.finite(reduced[k,i]) then
          accepted := false;
        elseif T.preferPivot(reduced[k,i],diagonal,true) then
          pivot := i;
          diagonal := reduced[k,i];
        end if;
      end for;
      if not accepted or diagonal == 0 then
        accepted := false;
        break;
      end if;
      if pivot <> k then
        for j in 1:width loop
          swap := reduced[j,k];
          reduced[j,k] := reduced[j,pivot];
          reduced[j,pivot] := swap;
        end for;
      end if;
      for j in k:width loop
        reduced[j,k] := T.normalize(reduced[j,k],diagonal);
      end for;
      for i in 1:n loop
        if i <> k then
          factor := reduced[k,i];
          for j in k:width loop
            reduced[j,i] := T.eliminate(reduced[j,i],factor,reduced[j,k]);
          end for;
        end if;
      end for;
    end for;
    for i in 1:n loop
      for j in n+1:width loop
        if not T.finite(reduced[j,i]) then
          accepted := false;
        end if;
      end for;
    end for;
  end if;
  annotation(Documentation(info="<html>
<p>For a square A and a matrix B of right-hand sides, pass
<code>transpose([A,B])</code>. The last rows of the result contain
the transpose of X satisfying A X = B. The transposed layout keeps each
row operation contiguous in column-major storage.</p>
<p>Partial pivoting selects the last largest magnitude on ties. Each pivot
row is normalized before eliminating both above and below it.</p>
</html>"));
end reduceAugmented;
