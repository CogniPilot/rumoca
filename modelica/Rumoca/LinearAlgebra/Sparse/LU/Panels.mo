// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
package Panels "Left-looking partial pivoting with adaptive panels"
  import Rumoca.LinearAlgebra.StructuralRank;
  import T = Rumoca.LinearAlgebra.Transformations;

protected
  function visit "Visit one source row in depth-first postorder using an explicit stack"
    input Integer root;
    input Integer step;
    input Integer width;
    input Integer position[:] "Pivot position of each row, zero if still available";
    input Integer lower[size(position,1)];
    input Integer reachEnd[size(position,1)] "Exclusive end of each pruned reach list";
    input Integer rows[:];
    input Integer previous[size(position,1)];
    input Integer pending[size(position,1)];
    input Integer finished[size(position,1)];
    input Integer frames[2,size(position,1)];
    input Real data[:,size(position,1)];
    input Integer pendingCount;
    input Integer finishedCount;
    output Integer visited[size(position,1)];
    output Integer candidates[size(position,1)];
    output Integer reached[size(position,1)];
    output Integer stack[2,size(position,1)];
    output Real panel[size(data,1),size(position,1)];
    output Integer available;
    output Integer complete;
  protected
    Integer depth;
    Integer row;
    Integer p;
    Integer active;
    Integer edge;
  algorithm
    visited := previous;
    candidates := pending;
    reached := finished;
    stack := frames;
    panel := data;
    available := pendingCount;
    complete := finishedCount;
    row := root;
    depth := 0;
    // Each iteration traverses an edge or finishes a row. Each pivot
    // is entered at most once across all roots of the same panel.
    for transition in 1:size(rows,1)+size(position,1)+1 loop
      if visited[row] <> step then
        visited[row] := step;
        for lane in 1:min(width,16) loop
          panel[lane,row] := 0.0;
        end for;
        p := position[row];
        if p == 0 then
          available := available + 1;
          candidates[available] := row;
        else
          depth := depth + 1;
          stack[1,depth] := row;
          stack[2,depth] := lower[p];
        end if;
      end if;
      if depth == 0 then
        break;
      end if;
      active := stack[1,depth];
      edge := stack[2,depth];
      if edge < reachEnd[position[active]] then
        stack[2,depth] := edge + 1;
        row := rows[edge];
      else
        complete := complete + 1;
        reached[complete] := active;
        depth := depth - 1;
        if depth == 0 then
          break;
        end if;
        row := active;
      end if;
    end for;
  end visit;

  function eliminate "Update the active lanes in one traversal of a lower column"
    input Real data[:,:];
    input Integer pivot;
    input Integer width;
    input Integer done "Lanes already factored";
    input Integer rows[:];
    input Real entries[size(rows,1)];
    input Integer first;
    input Integer past;
    output Real panel[size(data,1),size(data,2)];
  protected
    Real factors[16];
    Boolean needed;
    Integer row;
  algorithm
    panel := data;
    factors := fill(0.0,16);
    needed := false;
    for lane in 1:min(width,16) loop
      if lane > done then
        factors[lane] := panel[lane,pivot];
        needed := needed or factors[lane] <> 0.0;
      end if;
    end for;
    // Separate fixed-size loops let the backend vectorize both widths.
    if needed and width == 4 then
      for slot in max(1,first):min(past-1,size(rows,1)) loop
        row := rows[slot];
        for lane in 1:4 loop
          panel[lane,row] := T.eliminate(panel[lane,row],factors[lane],entries[slot]);
        end for;
      end for;
    elseif needed and size(data,1) == 16 then
      for slot in max(1,first):min(past-1,size(rows,1)) loop
        row := rows[slot];
        for lane in 1:16 loop
          panel[lane,row] := T.eliminate(panel[lane,row],factors[lane],entries[slot]);
        end for;
      end for;
    end if;
  end eliminate;

  function pivotIndex "Return a candidate slot, preferring the diagonal on nonzero ties"
    input Real panel[:,:];
    input Integer candidates[size(panel,2)];
    input Integer count;
    input Integer column;
    input Integer lane;
    output Integer index;
  protected
    Real largest;
    Real value;
  algorithm
    largest := 0.0;
    index := 0;
    for k in 1:min(count,size(panel,2)) loop
      value := panel[lane,candidates[k]];
      if not T.finite(value) then
        index := 0;
        break;
      end if;
      if T.preferPivot(value,largest,candidates[k] == column) then
        largest := value;
        index := k;
      end if;
    end for;
  end pivotIndex;

  function prune "Shorten symbolic reach only when the new pivot retains every pending row"
    input Integer sourceRows[:];
    input Real sourceEntries[size(sourceRows,1)];
    input Integer first;
    input Integer past;
    input Integer pivot;
    input Integer position[:];
    input Real panel[:,size(position,1)];
    input Integer lane;
    output Integer rows[size(sourceRows,1)];
    output Real entries[size(sourceRows,1)];
    output Integer reachEnd;
  protected
    Boolean through;
    Integer row;
    Real value;
  algorithm
    rows := sourceRows;
    entries := sourceEntries;
    through := false;
    reachEnd := past;
    for slot in max(1,first):min(past-1,size(rows,1)) loop
      row := rows[slot];
      if row == pivot then
        through := true;
      end if;
      // Exact cancellation removes the alternate path to this row.
      if position[row] == 0 and panel[lane,row] == 0.0 then
        through := false;
        break;
      end if;
    end for;
    if through then
      reachEnd := first;
      for slot in max(1,first):min(past-1,size(rows,1)) loop
        row := rows[slot];
        if position[row] <> 0 then
          value := entries[slot];
          rows[slot] := rows[reachEnd];
          entries[slot] := entries[reachEnd];
          rows[reachEnd] := row;
          entries[reachEnd] := value;
          reachEnd := reachEnd + 1;
        end if;
      end for;
    end if;
  end prune;

public
  function factor "Factor a checked square CSC matrix in a supplied structural order"
    input Integer colPtr[:];
    input Integer rowIdx[:];
    input Real values[size(rowIdx,1)];
    input Integer order[:];
    input Real storage[:] "Available off-diagonal slots including fill";
    output Integer pivots[size(order,1)];
    output Real diagonal[size(order,1)];
    output Integer first[size(colPtr,1)];
    output Integer lower[size(order,1)];
    output Integer rows[size(storage,1)];
    output Real entries[size(storage,1)];
    output Boolean ok;
    output Boolean exhausted "Retry with more storage only when this flag is true";
  protected
    Integer position[size(order,1)];
    Integer reachEnd[size(order,1)];
    Integer retry;
  algorithm
    (pivots,diagonal,first,lower,rows,entries,position,reachEnd,ok,retry) :=
      advance(colPtr,rowIdx,values,order,storage,fill(0,size(order,1)),
        zeros(size(order,1)),fill(1,size(colPtr,1)),fill(1,size(order,1)),
        fill(0,size(storage,1)),fill(0,size(order,1)),fill(0,size(order,1)),1,false);
    exhausted := retry > 0;
  end factor;

  function advance "Factor whole panels, optionally yielding before a panel needs more storage"
    input Integer colPtr[:];
    input Integer rowIdx[:];
    input Real values[size(rowIdx,1)];
    input Integer order[:];
    input Real storage[:];
    input Integer savedPivots[size(order,1)];
    input Real savedDiagonal[size(order,1)];
    input Integer savedFirst[size(colPtr,1)];
    input Integer savedLower[size(order,1)];
    input Integer savedRows[size(storage,1)];
    input Integer savedPosition[size(order,1)];
    input Integer savedReachEnd[size(order,1)];
    input Integer beginColumn "One for a fresh factorization or the previous retry column";
    input Boolean resumable "Reserve space for a whole panel before modifying the factors";
    output Integer pivots[size(order,1)];
    output Real diagonal[size(order,1)];
    output Integer first[size(colPtr,1)];
    output Integer lower[size(order,1)];
    output Integer rows[size(storage,1)];
    output Real entries[size(storage,1)];
    output Integer position[size(order,1)];
    output Integer reachEnd[size(order,1)];
    output Boolean ok;
    output Integer retry "Zero on completion or singularity, otherwise resume here with more slots";
  protected
    Integer n = size(order,1);
    Integer capacity = size(storage,1);
    Integer visited[size(order,1)];
    Integer candidates[size(order,1)];
    Integer reached[size(order,1)];
    Integer stack[2,size(order,1)];
    // Allocate 16 lanes only if the storage can hold more than 16*n
    // entries. Smaller factorizations keep their four-lane workspace.
    Real panel[4+12*min(1,div(size(storage,1),16*size(order,1)+1)),size(order,1)];
    Integer complete;
    Integer available;
    Integer start;
    Integer width;
    Integer column;
    Integer row;
    Integer k;
    Integer next;
    Integer pivot;
    Integer index;
    Integer prior;
    Integer last;
    Real value;
  algorithm
    entries := storage;
    pivots := savedPivots;
    diagonal := savedDiagonal;
    first := savedFirst;
    lower := savedLower;
    rows := savedRows;
    position := savedPosition;
    reachEnd := savedReachEnd;
    visited := fill(0,n);
    candidates := fill(0,n);
    reached := fill(0,n);
    stack := fill(0,2,n);
    panel := fill(0.0,size(panel,1),n);
    ok := n > 0 and size(colPtr,1) == n+1 and beginColumn >= 1 and beginColumn <= n;
    retry := 0;
    next := 1;
    if ok then
      if beginColumn == 1 then
        ok := StructuralRank.sparse(colPtr,rowIdx,values);
        position := fill(0,n);
        first[1] := 1;
      else
        next := first[beginColumn];
      end if;
    end if;
    start := beginColumn;
    for group in 1:div(n+3,4) loop
      if not ok or start > n then
        break;
      end if;
      // Base the width on committed fill, independent of capacity or
      // retries. Since next-1 <= capacity, a wide panel always fits.
      width := if next > 16*n+1 then 16 else 4;
      complete := 0;
      available := 0;
      for lane in 1:min(width,16) loop
        k := start+lane-1;
        if k > n then
          break;
        end if;
        column := order[k];
        for slot in max(1,colPtr[column]):min(colPtr[column+1]-1,size(rowIdx,1)) loop
          row := rowIdx[slot];
          if visited[row] <> start then
            (visited,candidates,reached,stack,panel,available,complete) := visit(
              row,start,width,position,lower,reachEnd,rows,visited,candidates,reached,
              stack,panel,available,complete);
          end if;
          panel[lane,row] := values[slot];
        end for;
      end for;
      // Every lane can store at most one entry per reached or available
      // row except its pivot. A pivot moves one row between the two sets.
      // Pause before updating any factor or pruning any existing column.
      if resumable and min(width,n-start+1)*(complete+available-1) > capacity-next+1 then
        retry := start;
        ok := false;
        break;
      end if;
      // Reverse postorder puts each prior pivot before its descendants.
      for i in 1:min(div(complete,2),n) loop
        row := reached[i];
        reached[i] := reached[complete+1-i];
        reached[complete+1-i] := row;
      end for;
      for i in 1:min(complete,n) loop
        row := reached[i];
        prior := position[row];
        if first[prior+1] > lower[prior] then
          panel := eliminate(panel,row,width,0,rows,entries,lower[prior],first[prior+1]);
        end if;
      end for;
      for lane in 1:min(width,16) loop
        k := start+lane-1;
        if k > n or not ok then
          break;
        end if;
        for i in 1:min(complete,n) loop
          row := reached[i];
          value := panel[lane,row];
          if not T.finite(value) then
            ok := false;
            break;
          end if;
          if value <> 0.0 then
            if next > capacity then
              retry := 1;
              ok := false;
              break;
            end if;
            rows[next] := row;
            entries[next] := value;
            next := next + 1;
          end if;
        end for;
        lower[k] := next;
        index := pivotIndex(panel,candidates,available,order[k],lane);
        if not ok or index == 0 then
          ok := false;
          break;
        end if;
        pivot := candidates[index];
        candidates[index] := candidates[available];
        available := available - 1;
        pivots[k] := pivot;
        diagonal[k] := panel[lane,pivot];
        for i in 1:min(available,n) loop
          row := candidates[i];
          value := panel[lane,row];
          if value <> 0.0 then
            if next > capacity then
              retry := 1;
              ok := false;
              break;
            end if;
            rows[next] := row;
            entries[next] := T.normalize(value,diagonal[k]);
            next := next + 1;
          end if;
        end for;
        if not ok then
          break;
        end if;
        position[pivot] := k;
        first[k+1] := next;
        reachEnd[k] := next;
        for slot in max(1,first[k]):min(lower[k]-1,capacity) loop
          prior := position[rows[slot]];
          if reachEnd[prior] == first[prior+1] then
            (rows,entries,last) := prune(rows,entries,lower[prior],first[prior+1],
              pivot,position,panel,lane);
            reachEnd[prior] := last;
          end if;
        end for;
        if next > lower[k] and k < n and lane < width then
          panel := eliminate(panel,pivot,width,lane,rows,entries,lower[k],next);
        end if;
        complete := complete + 1;
        reached[complete] := pivot;
      end for;
      start := start + width;
    end for;
  end advance;

  function substitute "Apply both triangular solves in pivot row coordinates"
    input Integer pivots[:];
    input Real diagonal[size(pivots,1)];
    input Integer first[:];
    input Integer lower[size(pivots,1)];
    input Integer rows[:];
    input Real entries[size(rows,1)];
    input Real rhs[size(pivots,1)];
    output Real work[size(pivots,1)];
  protected
    Integer row;
    Integer pivot;
    Real value;
  algorithm
    work := rhs;
    for k in 1:size(pivots,1) loop
      pivot := pivots[k];
      // Strict triangular entries never overwrite this pivot.
      value := work[pivot];
      for slot in max(1,lower[k]):min(first[k+1]-1,size(entries,1)) loop
        row := rows[slot];
        work[row] := T.eliminate(work[row],value,entries[slot]);
      end for;
    end for;
    for k in size(pivots,1):-1:1 loop
      pivot := pivots[k];
      value := T.normalize(work[pivot],diagonal[k]);
      work[pivot] := value;
      for slot in max(1,first[k]):min(lower[k]-1,size(entries,1)) loop
        row := rows[slot];
        work[row] := T.eliminate(work[row],value,entries[slot]);
      end for;
    end for;
  end substitute;
  annotation(Documentation(info="<html>
<p>Panel factorization can run out of storage before all columns are complete. Check both
<code>ok</code> and <code>retry</code>. A positive retry index indicates where to
resume with more slots. A zero index can indicate either completion or singularity.</p>
</html>"));
end Panels;
