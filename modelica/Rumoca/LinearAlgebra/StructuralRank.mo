// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package StructuralRank "Structural tests on the actual nonzero entries"

  function singletonPivots "Rows that force coordinates of every null vector to zero"
    input Integer ptr[:] "One-based column pointers of a checked square nonzero pattern";
    input Integer rows[:] "Distinct row indices in each column";
    output Integer pivot[size(ptr,1)-1] "Forcing row per column, or zero when unresolved";
  protected
    Integer n=size(ptr,1)-1;
    Integer degree[size(ptr,1)-1], remaining[size(ptr,1)-1], queue[size(ptr,1)-1];
    Integer row, column, tail=0;
  algorithm
    pivot := fill(0,n);
    degree := fill(0,n);
    remaining := fill(0,n);
    queue := fill(0,n);
    // When a row has a single term left, its index sum names that column.
    for j in 1:n loop
      for p in max(1,ptr[j]):min(ptr[j+1]-1,size(rows,1)) loop
        row := rows[p];
        degree[row] := degree[row]+1;
        remaining[row] := remaining[row]+j;
      end for;
    end for;
    for i in 1:n loop
      if degree[i]==1 then
        tail := tail+1;
        queue[tail] := i;
      end if;
    end for;
    // Degrees only decrease. Each row enters the queue at most once, and
    // another queued row may already have eliminated its last column.
    for k in 1:n loop
      if k>tail then break; end if;
      row := queue[k];
      if degree[row]==1 then
        column := remaining[row];
        pivot[column] := row;
        for p in max(1,ptr[column]):min(ptr[column+1]-1,size(rows,1)) loop
          row := rows[p];
          degree[row] := degree[row]-1;
          remaining[row] := remaining[row]-column;
          if degree[row]==1 then
            tail := tail+1;
            queue[tail] := row;
          end if;
        end for;
      end if;
    end for;
  end singletonPivots;

  function coversColumns "Find one distinct row per column by alternating paths"
    input Integer ptr[:] "One-based pointers of a checked square pattern";
    input Integer rows[:] "Zero skips a stored entry whose coefficient vanished";
    output Boolean covered;
  protected
    Integer n = size(ptr,1)-1;
    Integer owner[size(ptr,1)-1], matched[size(ptr,1)-1];
    Integer seen[size(ptr,1)-1], parent[size(ptr,1)-1], queue[size(ptr,1)-1];
    Integer column, row, tail, vacant, previous;
    Boolean unvisited;
  algorithm
    owner := fill(0,n);
    matched := fill(0,n);
    seen := fill(0,n);
    parent := fill(0,n);
    queue := fill(0,n);
    covered := true;
    for root in 1:n loop
      queue[1] := root;
      tail := 1;
      vacant := 0;
      // A matched column enters the queue through its unique row.
      // Each row is visited once per root, so the queue fits in n.
      for k in 1:root loop
        if k > tail or vacant <> 0 then
          break;
        end if;
        column := queue[k];
        for p in max(1,ptr[column]):min(ptr[column+1]-1,size(rows,1)) loop
          row := rows[p];
          unvisited := if row == 0 then false else seen[row] <> root;
          if unvisited then
            seen[row] := root;
            parent[row] := column;
            if owner[row] == 0 then
              vacant := row;
              break;
            end if;
            tail := tail+1;
            queue[tail] := owner[row];
          end if;
        end for;
      end for;
      if vacant == 0 then
        covered := false;
        break;
      end if;
      // Reverse the path from the free row to the unmatched root.
      for k in 1:root loop
        column := parent[vacant];
        previous := matched[column];
        owner[vacant] := column;
        matched[column] := vacant;
        vacant := previous;
        if vacant == 0 then
          break;
        end if;
      end for;
    end for;
  end coversColumns;

  function sparse "Check a square CSC input before elimination introduces fill"
    input Integer ptr[:];
    input Integer index[:];
    input Real values[size(index,1)];
    output Boolean covered;
  protected
    Boolean diagonal;
  algorithm
    covered := true;
    for j in 1:size(ptr,1)-1 loop
      diagonal := false;
      for p in max(1,ptr[j]):min(ptr[j+1]-1,size(index,1)) loop
        if index[p] == j then
          diagonal := values[p] <> 0.0;
          break;
        end if;
      end for;
      if not diagonal then
        covered := sparseMatching(ptr,index,values);
        break;
      end if;
    end for;
  end sparse;

  function sparseMatching "Omit numerical zeros while preserving the caller's pattern"
    input Integer ptr[:];
    input Integer index[:];
    input Real values[size(index,1)];
    output Boolean covered;
  protected
    Integer active[size(index,1)];
  algorithm
    active := index;
    for p in 1:size(index,1) loop
      if values[p] == 0.0 then
        active[p] := 0;
      end if;
    end for;
    covered := coversColumns(ptr,active);
  end sparseMatching;

  function packed "Check a leading square matrix or a pivoted band before its first update"
    input Real A[:,:];
    input Integer center "Packed index of the diagonal, or zero for the first n rows of an n-column input";
    output Boolean covered;
  algorithm
    covered := if center == 0 then size(A,1) >= size(A,2)
      else center > 0 and center <= size(A,1) and size(A,1)-center < center;
    for j in 1:size(A,2) loop
      if not covered then
        break;
      end if;
      if A[if center == 0 then j else center,j] == 0.0 then
        covered := packedMatching(A,center);
        break;
      end if;
    end for;
  end packed;

  function packedMatching "Extract the nonzero row indices of a dense matrix or a compact band"
    input Real A[:,:];
    input Integer center;
    output Boolean covered;
  protected
    Integer n = size(A,2);
    Integer height = size(A,1);
    Integer ptr[size(A,2)+1];
    Integer rows[size(A,1)*size(A,2)];
    Integer first, last, row, next;
  algorithm
    ptr := fill(1,n+1);
    rows := fill(0,height*n);
    next := 1;
    // The first height-center slots in a packed column are reserved for fill.
    first := if center == 0 then 1 else height-center+1;
    last := if center == 0 then n else height;
    for j in 1:n loop
      for i in max(1,first):min(height,last) loop
        row := if center == 0 then i else j+i-center;
        if row >= 1 and row <= n and A[i,j] <> 0.0 then
          rows[next] := row;
          next := next+1;
        end if;
      end for;
      ptr[j+1] := next;
    end for;
    covered := coversColumns(ptr,rows);
  end packedMatching;

  annotation(Documentation(info="<html>
<p>Every nonzero term in a square determinant selects one distinct nonzero
entry per row and column. If no such selection exists, the matrix is singular
even if roundoff leaves a small nonzero pivot. A full matching is only a
necessary condition. Numerical pivoting still checks the factors.</p>
</html>"));
end StructuralRank;
