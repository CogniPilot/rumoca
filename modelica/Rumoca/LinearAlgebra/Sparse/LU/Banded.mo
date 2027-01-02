// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
package Banded "Partial pivoting in compact storage for narrow CSC patterns"
  import Rumoca.LinearAlgebra.StructuralRank;
  import T = Rumoca.LinearAlgebra.Transformations;

  function storageHeight "Packed height after orienting the narrow side below the diagonal"
    input Integer below;
    input Integer above;
    output Integer height;
  algorithm
    height := below+above+min(below,above)+1;
  end storageHeight;

  function layout "Band bounds and packed slots after a symmetric permutation"
    input Integer colPtr[:];
    input Integer rowIdx[:];
    input Integer permutation[:] "Permutation of a checked square CSC pattern";
    input Integer heightLimit = 3*size(permutation,1);
    output Integer order[size(permutation,1)];
    output Integer slot[size(rowIdx,1)];
    output Integer below;
    output Integer above;
    output Integer height "Zero for an over-budget band. The order then stays unchanged";
  protected
    Integer n = size(permutation,1);
    Integer position[size(permutation,1)];
    Integer j;
    Integer swap;
    Boolean reverseOrder;
  algorithm
    order := permutation;
    position := fill(0,n);
    slot := fill(0,size(rowIdx,1));
    below := 0;
    above := 0;
    height := 1;
    for k in 1:n loop
      position[order[k]] := k;
    end for;
    for k in 1:n loop
      j := order[k];
      for p in max(1,colPtr[j]):min(colPtr[j+1]-1,size(rowIdx,1)) loop
        slot[p] := position[rowIdx[p]]-k;
        below := max(below,slot[p]);
        above := max(above,-slot[p]);
      end for;
      height := storageHeight(below,above);
      if height > heightLimit then
        height := 0;
        break;
      end if;
    end for;
    // Reversing both axes exchanges the two bandwidths. Minimize the
    // additional rows reserved for pivoting. A triangular system then
    // requires only back substitution, with no elimination roundoff.
    reverseOrder := height > 0 and below > above;
    if reverseOrder then
      swap := below;
      below := above;
      above := swap;
      for k in 1:div(n,2) loop
        swap := order[k];
        order[k] := order[n+1-k];
        order[n+1-k] := swap;
      end for;
    end if;
    if height > 0 then
      for k in 1:n loop
        j := order[k];
        for p in max(1,colPtr[j]):min(colPtr[j+1]-1,size(rowIdx,1)) loop
          slot[p] := (k-1)*height+below+above+1+(if reverseOrder then -slot[p] else slot[p]);
        end for;
      end for;
    end if;
  end layout;

  function factor "Retain the multipliers in the row order at each pivot"
    input Real packed[:,:] "Column j stores row i at center+i-j, with zeros outside the input band";
    input Integer below;
    input Integer above;
    output Real band[size(packed,1),size(packed,2)];
    output Integer pivots[size(packed,2)];
    output Boolean ok;
  protected
    Integer n = size(packed,2);
    Integer center = below+above+1;
    Integer last;
    Integer shift;
    Integer index;
    Integer count;
    Real diagonal;
    Real value;
    Real coefficient;
  algorithm
    band := packed;
    pivots := fill(0,n);
    ok := n > 0 and below >= 0 and above >= 0 and size(packed,1) == center+below;
    if ok then
      ok := StructuralRank.packed(band,center);
    end if;
    last := 0;
    for k in 1:n loop
      if not ok then
        break;
      end if;
      shift := 0;
      diagonal := band[center,k];
      count := min(below,n-k);
      ok := T.finite(diagonal);
      for i in 1:min(count,n) loop
        value := band[center+i,k];
        ok := ok and T.finite(value);
        if T.preferPivot(value,diagonal,false) then
          shift := i;
          diagonal := value;
        end if;
      end for;
      if not ok or diagonal == 0.0 then
        ok := false;
        break;
      end if;
      pivots[k] := k+shift;
      band[center+shift,k] := band[center,k];
      band[center,k] := diagonal;
      for i in 1:min(count,n) loop
        band[center+i,k] := T.multiplier(band[center+i,k],diagonal);
      end for;
      // The pivot row can reach at most its original right boundary or
      // the last column already touched by an earlier row exchange.
      last := max(last,min(n,k+shift+above));
      for offset in 1:min(last-k,n) loop
        index := center-offset;
        coefficient := band[index+shift,k+offset];
        if not T.finite(coefficient) then
          ok := false;
          break;
        end if;
        if shift <> 0 then
          band[index+shift,k+offset] := band[index,k+offset];
          band[index,k+offset] := coefficient;
        end if;
        if coefficient <> 0.0 then
          for i in 1:min(count,n) loop
            band[index+i,k+offset] := T.eliminate(
              band[index+i,k+offset],coefficient,band[center+i,k]);
          end for;
        end if;
      end for;
    end for;
  end factor;

  function solveTridiagonal "Natural ordering, one sub- and superdiagonal, no exchanged rows"
    input Real band[4,:] "Accepted factor with identity permutation and pivots";
    input Real b[size(band,2)];
    output Real x[size(band,2)];
    output Boolean ok;
  protected
    Integer n = size(band,2);
    Real value;
  algorithm
    x := b;
    ok := true;
    // Without a row exchange the reserved upper fill row is zero.
    for k in 2:n loop
      x[k] := T.eliminate(x[k],x[k-1],band[4,k-1]);
    end for;
    for k in n:-1:1 loop
      value := T.normalize(x[k],band[3,k]);
      if not T.finite(value) then
        ok := false;
        break;
      end if;
      x[k] := value;
      if k > 1 then
        x[k-1] := T.eliminate(x[k-1],value,band[2,k]);
      end if;
    end for;
  end solveTridiagonal;

  function solve "Apply the pivot at its elimination step in original RHS storage"
    input Real band[:,:];
    input Integer below;
    input Integer pivots[size(band,2)];
    input Integer order[size(band,2)];
    input Real b[size(band,2)];
    output Real x[size(band,2)];
    output Boolean ok "False when the solution is not representable";
  protected
    Integer n = size(band,2);
    Integer center = size(band,1)-below;
    Integer row;
    Real value;
  algorithm
    x := b;
    ok := true;
    for k in 1:n loop
      row := order[pivots[k]];
      value := x[row];
      x[row] := x[order[k]];
      x[order[k]] := value;
      for i in 1:min(below,n-k) loop
        row := order[k+i];
        x[row] := T.eliminate(x[row],value,band[center+i,k]);
      end for;
    end for;
    for k in n:-1:1 loop
      value := T.normalize(x[order[k]],band[center,k]);
      if not T.finite(value) then
        ok := false;
        break;
      end if;
      x[order[k]] := value;
      for i in 1:min(center-1,k-1) loop
        row := order[k-i];
        x[row] := T.eliminate(x[row],value,band[center-i,k]);
      end for;
    end for;
    annotation(Inline=true);
  end solve;
  annotation(Documentation(info="<html>
<p>Use this storage for a narrow band in compressed-column form.
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.LU.Banded.layout\">layout</a> maps
entries to slots after permutation. Use the general solve when rows have been
exchanged. The tridiagonal shortcut assumes natural ordering and no exchanges.</p>
</html>"));
end Banded;
