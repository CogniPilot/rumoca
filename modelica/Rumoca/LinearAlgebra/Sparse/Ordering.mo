// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
package Ordering "Structural ordering of square compressed-column matrices"

  function unionPattern "Form A union transpose(A), excluding loops and repeated edges"
    input Integer colPtr[:];
    input Integer rowIdx[:];
    output Integer first[size(colPtr,1)];
    output Integer neighbors[2*size(rowIdx,1)];
    output Integer degree[size(colPtr,1)-1];
    output Integer profile;
  protected
    Integer n = size(colPtr,1)-1;
    Integer cursor[size(colPtr,1)-1];
    Integer seen[size(colPtr,1)-1];
    Integer row;
    Integer low;
  algorithm
    first := fill(0,n+1);
    neighbors := fill(0,2*size(rowIdx,1));
    degree := fill(0,n);
    cursor := fill(0,n);
    seen := fill(0,n);
    profile := 0;
    for j in 1:n loop
      for k in max(1,colPtr[j]):min(colPtr[j+1]-1,size(rowIdx,1)) loop
        row := rowIdx[k];
        if row <> j then
          first[j+1] := first[j+1]+1;
          first[row+1] := first[row+1]+1;
        end if;
      end for;
    end for;
    first[1] := 1;
    for j in 1:n loop
      first[j+1] := first[j+1]+first[j];
      cursor[j] := first[j];
    end for;
    for j in 1:n loop
      for k in max(1,colPtr[j]):min(colPtr[j+1]-1,size(rowIdx,1)) loop
        row := rowIdx[k];
        if row <> j then
          neighbors[cursor[j]] := row;
          neighbors[cursor[row]] := j;
          cursor[j] := cursor[j]+1;
          cursor[row] := cursor[row]+1;
        end if;
      end for;
    end for;
    // Each distinct neighbor occupies one of the first degree[j] slots.
    for j in 1:n loop
      low := j;
      for k in max(1,first[j]):min(first[j+1]-1,size(neighbors,1)) loop
        row := neighbors[k];
        if seen[row] <> j then
          seen[row] := j;
          low := min(low,row);
          neighbors[first[j]+degree[j]] := row;
          degree[j] := degree[j]+1;
        end if;
      end for;
      profile := profile+j-low;
    end for;
  end unionPattern;

  function adjacency "Copy just one orientation when the pattern is symmetric"
    input Integer colPtr[:];
    input Integer rowIdx[:];
    output Integer first[size(colPtr,1)];
    output Integer neighbors[2*size(rowIdx,1)];
    output Integer degree[size(colPtr,1)-1];
    output Integer profile;
  protected
    Integer n = size(colPtr,1)-1;
    Integer cursor[size(colPtr,1)-1];
    Integer row, low, previous, k;
    Boolean symmetric;
  algorithm
    first := fill(0,n+1);
    neighbors := fill(0,2*size(rowIdx,1));
    degree := fill(0,n);
    cursor := fill(0,n);
    profile := 0;
    symmetric := true;
    for j in 1:n loop
      first[j] := colPtr[j];
      cursor[j] := colPtr[j];
    end for;
    first[n+1] := colPtr[n+1];
    // The transpose visits each row in increasing column order. Consume
    // one matching slot per edge. Success exhausts every cursor because
    // the transpose and the original have the same number of entries.
    for j in 1:n loop
      if not symmetric then
        break;
      end if;
      previous := 0;
      low := j;
      for slot in max(1,colPtr[j]):min(colPtr[j+1]-1,size(rowIdx,1)) loop
        row := rowIdx[slot];
        k := cursor[row];
        if row <= previous or k >= colPtr[row+1] then
          symmetric := false;
          break;
        end if;
        if rowIdx[k] <> j then
          symmetric := false;
          break;
        end if;
        cursor[row] := k+1;
        previous := row;
        if row <> j then
          neighbors[first[j]+degree[j]] := row;
          degree[j] := degree[j]+1;
          low := min(low,row);
        end if;
      end for;
      profile := profile+j-low;
    end for;
    if not symmetric then
      (first,neighbors,degree,profile) := unionPattern(colPtr,rowIdx);
    end if;
  end adjacency;

  function byDegree "Stable counting sort of vertices and all adjacency lists"
    input Integer first[:];
    input Integer neighbors[:];
    input Integer degree[:];
    output Integer roots[size(degree,1)];
    output Integer sorted[size(neighbors,1)];
  protected
    Integer n = size(degree,1);
    Integer cursor[size(degree,1)];
    Integer next;
    Integer d;
    Integer source;
    Integer target;
  algorithm
    roots := fill(0,n);
    sorted := fill(0,size(neighbors,1));
    cursor := fill(0,n);
    for j in 1:n loop
      d := degree[j]+1;
      cursor[d] := cursor[d]+1;
    end for;
    next := 1;
    for j in 1:n loop
      d := cursor[j];
      cursor[j] := next;
      next := next+d;
    end for;
    for j in 1:n loop
      d := degree[j]+1;
      roots[cursor[d]] := j;
      cursor[d] := cursor[d]+1;
    end for;
    for j in 1:n loop
      cursor[j] := first[j];
    end for;
    // Scatter each vertex into its neighbors' lists in the same order.
    for j in 1:n loop
      source := roots[j];
      for k in max(1,first[source]):min(first[source]+degree[source]-1,size(neighbors,1)) loop
        target := neighbors[k];
        sorted[cursor[target]] := source;
        cursor[target] := cursor[target]+1;
      end for;
    end for;
  end byDegree;

  function reverseBreadthFirst "Enumerate connected components from minimum-degree roots"
    input Integer first[:];
    input Integer sorted[:];
    input Integer degree[:];
    input Integer roots[size(degree,1)];
    output Integer order[size(degree,1)];
    output Integer profile;
  protected
    Integer n = size(degree,1);
    Integer position[size(degree,1)];
    Integer head;
    Integer tail;
    Integer vertex;
    Integer row;
    Integer low;
  algorithm
    position := fill(0,n);
    order := fill(0,n);
    profile := 0;
    head := n;
    tail := n;
    for root in 1:n loop
      vertex := roots[root];
      if position[vertex] == 0 then
        order[tail] := vertex;
        position[vertex] := tail;
        tail := tail-1;
        // The queue grows from the end so its final storage is the ordering.
        for step in 1:n loop
          if head == tail then
            break;
          end if;
          vertex := order[head];
          head := head-1;
          // Enqueuing fixes a vertex's final position. All neighbors have
          // one by the end of this visit, so the row profile is final too.
          low := position[vertex];
          for k in max(1,first[vertex]):min(first[vertex]+degree[vertex]-1,size(sorted,1)) loop
            row := sorted[k];
            if position[row] == 0 then
              order[tail] := row;
              position[row] := tail;
              tail := tail-1;
            end if;
            low := min(low,position[row]);
          end for;
          profile := profile+position[vertex]-low;
        end for;
      end if;
    end for;
  end reverseBreadthFirst;

  function foldColumn "Original column at a position in the order 1,n,2,n-1,..."
    input Integer position;
    input Integer n;
    output Integer column;
  algorithm
    column := if 2*div(position,2) == position then n+1-div(position,2) else div(position,2)+1;
  end foldColumn;

  function narrowerFold "Reduce bandwidth without growing the lower envelope"
    input Integer first[:];
    input Integer neighbors[:];
    input Integer degree[:];
    input Integer original;
    output Boolean prefer;
  protected
    Integer n = size(degree,1);
    Integer low, high, width, foldedWidth, profile, gap;
  algorithm
    width := 0;
    foldedWidth := 0;
    profile := 0;
    for j in 1:n loop
      low := j;
      high := j;
      for k in max(1,first[j]):min(first[j]+degree[j]-1,size(neighbors,1)) loop
        low := min(low,neighbors[k]);
        high := max(high,neighbors[k]);
      end for;
      // The folded position of i is min(2*i-1,2*(n+1-i)).
      // Its minimum over a neighborhood occurs at the low or high end.
      gap := min(2*j-1,2*(n+1-j))-min(2*low-1,2*(n+1-high));
      width := max(width,j-low);
      foldedWidth := max(foldedWidth,gap);
      profile := profile+gap;
      if profile > original then
        break;
      end if;
    end for;
    prefer := profile <= original and foldedWidth < width;
  end narrowerFold;

  function graphOrder "Reduce the envelope, breaking ties with a strictly narrower fold"
    input Integer colPtr[:] "Column pointers of a checked square CSC pattern";
    input Integer rowIdx[:];
    output Integer order[size(colPtr,1)-1];
  protected
    Integer n = size(colPtr,1)-1;
    Integer first[size(colPtr,1)];
    Integer neighbors[2*size(rowIdx,1)];
    Integer sorted[2*size(rowIdx,1)];
    Integer degree[size(colPtr,1)-1];
    Integer roots[size(colPtr,1)-1];
    Integer original;
    Integer candidate;
    Integer edges;
    Boolean fold;
  algorithm
    order := fill(0,n);
    (first,neighbors,degree,original) := adjacency(colPtr,rowIdx);
    edges := 0;
    for j in 1:n loop
      edges := edges+degree[j];
    end for;
    // A row's lower envelope contains at least its lower neighbors.
    // Equality with the undirected edge count proves a minimum profile.
    candidate := original;
    if original > div(edges,2) then
      (roots,sorted) := byDegree(first,neighbors,degree);
      (order,candidate) := reverseBreadthFirst(first,sorted,degree,roots);
    end if;
    if candidate >= original then
      fold := false;
      if original > div(edges,2) then
        fold := narrowerFold(first,neighbors,degree,original);
      end if;
      for j in 1:n loop
        order[j] := if fold then foldColumn(j,n) else j;
      end for;
    end if;
  end graphOrder;

  function consecutiveEnvelope "Sufficient condition for an already minimum profile"
    input Integer colPtr[:];
    input Integer rowIdx[:];
    output Boolean consecutive;
  protected
    Integer start;
    Integer past;
    Integer low;
    Integer high;
    Integer previous;
  algorithm
    consecutive := true;
    previous := 0;
    for j in 1:size(colPtr,1)-1 loop
      start := colPtr[j];
      past := colPtr[j+1];
      if start == past then
        consecutive := false;
        break;
      end if;
      low := rowIdx[start];
      high := rowIdx[past-1];
      // Sorted distinct rows with no holes include every row from low
      // through j. If high never decreases, the earlier columns reaching
      // j also form a suffix. Their union leaves no holes below j.
      if low > j or high < j or high < previous or high-low+1 <> past-start then
        consecutive := false;
        break;
      end if;
      previous := high;
    end for;
  end consecutiveEnvelope;

  function foldFits "A compact symmetric permutation for periodically coupled bands"
    import Rumoca.LinearAlgebra.Sparse.LU.Banded.storageHeight;
    input Integer colPtr[:];
    input Integer rowIdx[:];
    input Integer heightLimit;
    output Boolean fits;
  protected
    Integer n = size(colPtr,1)-1;
    Integer distance;
    Integer below;
    Integer above;
    Integer radius = div(heightLimit-1,6);
  algorithm
    // In the order 1,n,2,n-1,... adjacent vertices of the cycle are
    // at most two positions apart. A circular radius r thus requires
    // at most 2r subdiagonals, 2r superdiagonals and 2r rows of fill.
    fits := radius > 0;
    below := 0;
    above := 0;
    for j in 1:n loop
      if not fits then
        break;
      end if;
      for k in max(1,colPtr[j]):min(colPtr[j+1]-1,size(rowIdx,1)) loop
        distance := rowIdx[k]-j;
        if min(abs(distance),n-abs(distance)) > radius then
          fits := false;
          break;
        end if;
        below := max(below,distance);
        above := max(above,-distance);
      end for;
    end for;
    fits := fits and storageHeight(below,above) > heightLimit;
  end foldFits;

  function reduceProfile "Order a checked square CSC pattern without expanding a minimum envelope"
    input Integer colPtr[:];
    input Integer rowIdx[:];
    input Integer heightLimit = 0 "Positive to allow folding into a compact pivoted band";
    output Integer order[size(colPtr,1)-1];
  protected
    Integer n = size(colPtr,1)-1;
  algorithm
    if consecutiveEnvelope(colPtr,rowIdx) then
      order := fill(0,n);
      for j in 1:n loop
        order[j] := j;
      end for;
    elseif foldFits(colPtr,rowIdx,heightLimit) then
      order := fill(0,n);
      for j in 1:n loop
        order[j] := foldColumn(j,n);
      end for;
    else
      order := graphOrder(colPtr,rowIdx);
    end if;
  end reduceProfile;
  annotation(Documentation(info="<html>
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Ordering.reduceProfile\">reduceProfile</a> operates on a checked square compressed-column pattern. Ordering uses the positions of entries. A narrow envelope can reduce storage, but it says nothing about the magnitudes or numerical suitability of the pivots.
</html>"));
end Ordering;
