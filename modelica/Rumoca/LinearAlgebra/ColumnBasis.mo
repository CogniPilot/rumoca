// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package ColumnBasis "Choose independent columns by reorthogonalization and pivoted QR"
  import C = Rumoca.LinearAlgebra.ColumnOperations;
  import T = Rumoca.LinearAlgebra.Transformations;
  import S = Rumoca.LinearAlgebra.ColumnScaling;
  import QR = Rumoca.LinearAlgebra.ColumnQR;

  function project "Subtract a unit direction where the two supports intersect"
    input Real A[:,:];
    input Boolean occupied[size(A,1),size(A,2)];
    input Integer direction;
    input Integer column;
    output Real work[size(A,1),size(A,2)];
    output Boolean support[size(A,1),size(A,2)];
    output Boolean overlap;
  protected
    Real coefficient;
  algorithm
    work := A;
    support := occupied;
    overlap := false;
    for i in 1:size(A,1) loop
      if support[i,column] and support[i,direction] then
        overlap := true;
        break;
      end if;
    end for;
    if overlap then
      coefficient := C.dotFrom(work[:,direction],work[:,column],1);
      for i in 1:size(A,1) loop
        work[i,column] := T.eliminate(work[i,column],coefficient,work[i,direction]);
        support[i,column] := support[i,column] or support[i,direction];
      end for;
    end if;
  end project;

  function against "Two ordered Gram-Schmidt passes against the chosen prefix"
    input Real A[:,:];
    input Boolean occupied[size(A,1),size(A,2)];
    input Integer order[size(A,2)];
    input Integer count;
    input Integer column;
    output Real work[size(A,1),size(A,2)];
    output Boolean support[size(A,1),size(A,2)];
  algorithm
    work := A;
    support := occupied;
    for pass in 1:2 loop
      for k in 1:min(count,size(order,1)) loop
        (work,support) := project(work,support,order[k],column);
      end for;
    end for;
  end against;

  function append "Normalize a direction only when its remainder clears its own limit"
    input Real A[:,:];
    input Boolean occupied[size(A,1),size(A,2)];
    input Integer order[size(A,2)];
    input Integer count;
    input Integer column;
    input Real limit;
    output Real work[size(A,1),size(A,2)];
    output Boolean support[size(A,1),size(A,2)];
    output Boolean finite;
    output Boolean accepted;
  protected
    Real length;
  algorithm
    work := A;
    support := occupied;
    (work,support) := against(work,support,order,count,column);
    length := C.normFrom(work[:,column],1);
    finite := T.finite(length);
    accepted := finite and length > limit;
    if accepted then
      for i in 1:size(A,1) loop
        work[i,column] := T.normalize(work[i,column],length);
      end for;
    end if;
  end append;

  function largestRemainder "Keep the earliest declared column free among near ties"
    input Real lengths[:];
    input Real limits[size(lengths,1)];
    input Boolean available[size(lengths,1)];
    output Integer column "Zero if no admissible remainder is left";
  protected
    Real largest = 0.0;
    Real lower;
  algorithm
    for j in 1:size(lengths,1) loop
      if available[j] and lengths[j] > limits[j] then
        largest := max(largest,lengths[j]);
      end if;
    end for;
    lower := T.remainderFloor(largest);
    column := 0;
    for j in 1:size(lengths,1) loop
      if available[j] and lengths[j] > limits[j] and lengths[j] >= lower then
        column := j;
      end if;
    end for;
  end largestRemainder;

  function chooseGroup "Use the largest residuals in one priority group"
    input Real A[:,:];
    input Boolean occupied[size(A,1),size(A,2)];
    input Integer seed[size(A,2)];
    input Real limits[size(A,2)];
    input Integer policy[size(A,2)];
    input Integer priority;
    output Real work[size(A,1),size(A,2)];
    output Boolean support[size(A,1),size(A,2)];
    output Integer order[size(A,2)];
    output Boolean finite;
    output Integer count;
  protected
    Integer n = size(A,2);
    Integer column;
    Boolean accepted;
    Boolean overlap;
    Boolean available[size(A,2)];
    Real lengths[size(A,2)];
  algorithm
    work := A;
    support := occupied;
    order := seed;
    finite := true;
    count := 0;
    lengths := fill(0.0,n);
    available := fill(false,n);
    for j in 1:n loop
      available[j] := policy[j] == priority;
    end for;
    for k in 1:n loop
      if order[k] == 0 then
        break;
      end if;
      count := count + 1;
      available[order[k]] := false;
    end for;
    for j in 1:n loop
      if available[j] then
        (work,support) := against(work,support,order,count,j);
        lengths[j] := C.normFrom(work[:,j],1);
      end if;
    end for;
    // Each iteration consumes one column, even if a second check rejects it.
    for attempt in 1:n loop
      if count >= size(A,1) then
        break;
      end if;
      column := largestRemainder(lengths,limits,available);
      if column == 0 then
        break;
      end if;
      available[column] := false;
      (work,support,finite,accepted) := append(work,support,order,count,column,limits[column]);
      if not finite then
        break;
      end if;
      if accepted then
        count := count + 1;
        order[count] := column;
        for j in 1:n loop
          if available[j] then
            (work,support,overlap) := project(work,support,column,j);
            if overlap then
              (work,support) := project(work,support,column,j);
              lengths[j] := C.normFrom(work[:,j],1);
            end if;
          end if;
        end for;
      end if;
    end for;
  end chooseGroup;

  function nextGroup "Return the next eligible priority, zero when exhausted"
    input Integer policy[:];
    input Integer previous;
    output Integer priority;
  algorithm
    priority := 0;
    for j in 1:size(policy,1) loop
      if policy[j] > previous and (priority == 0 or policy[j] < priority) then
        priority := policy[j];
      end if;
    end for;
  end nextGroup;

  function extendBasis "Rebuild the prefix, take required columns, then exhaust priority groups"
    input Real A[:,:];
    input Real shares[size(A,2)];
    input Integer policy[size(A,2)] "Negative required, zero excluded, positive priorities taken in ascending order";
    input Integer seed[size(A,2)] "Previously chosen columns, padded on the right with zeros";
    input Real epsilon;
    output Integer order[size(A,2)];
    output Real work[size(A,1),size(A,2)];
    output Boolean finite;
    output Boolean accepted;
  protected
    Integer m = size(A,1);
    Integer n = size(A,2);
    Integer count;
    Integer column;
    Integer priority;
    Real whole;
    Boolean support[size(A,1),size(A,2)];
    Boolean chosen[size(A,2)];
    Real limits[size(A,2)];
  algorithm
    work := A;
    order := seed;
    whole := T.rankThreshold(m,n,epsilon,S.largestColumn(work));
    limits := fill(0.0,n);
    chosen := fill(false,n);
    support := fill(false,m,n);
    for j in 1:n loop
      limits[j] := T.scaleEntry(whole,shares[j]);
      for i in 1:m loop
        support[i,j] := work[i,j] <> 0.0;
      end for;
    end for;
    finite := true;
    accepted := m <= n;
    count := 0;
    for k in 1:n loop
      column := order[k];
      if column == 0 or not accepted then
        break;
      end if;
      if column < 1 or column > n then
        accepted := false;
        break;
      end if;
      if chosen[column] or policy[column] == 0 then
        accepted := false;
        break;
      end if;
      (work,support,finite,accepted) := append(work,support,order,count,column,limits[column]);
      if accepted then
        count := count + 1;
        chosen[column] := true;
      end if;
    end for;
    for j in 1:n loop
      if not accepted then
        break;
      end if;
      if policy[j] < 0 and not chosen[j] then
        (work,support,finite,accepted) := append(work,support,order,count,j,limits[j]);
        if accepted then
          count := count + 1;
          order[count] := j;
        end if;
      end if;
    end for;
    priority := 0;
    for group in 1:n loop
      if not accepted or count >= m then
        break;
      end if;
      priority := nextGroup(policy,priority);
      if priority == 0 then
        break;
      end if;
      (work,support,order,finite,count) := chooseGroup(work,support,order,limits,policy,priority);
      accepted := finite;
    end for;
    accepted := accepted and count == m;
  end extendBasis;

  function freeColumns "Columns outside the ordered prefix, in declaration order"
    input Integer order[:];
    output Boolean free[size(order,1)];
  algorithm
    free := fill(true,size(order,1));
    for k in 1:size(order,1) loop
      if order[k] == 0 then
        break;
      end if;
      free[order[k]] := false;
    end for;
  end freeColumns;

  function fullRank "Check the selected block against its leading pivot after column scaling"
    input Real A[:,:];
    input Boolean free[size(A,2)];
    input Real shares[size(A,2)];
    input Real epsilon;
    output Boolean regular;
  protected
    Integer m = size(A,1);
    Integer count;
    Real selected[size(A,1),size(A,1)];
    Real pivots[min(size(A,1),size(A,1))];
    Real least;
  algorithm
    selected := fill(0.0,m,m);
    count := 0;
    for j in 1:size(A,2) loop
      if not free[j] then
        count := count + 1;
        if count > m then
          break;
        end if;
        for i in 1:m loop
          selected[i,count] := T.normalize(A[i,j],shares[j]);
        end for;
      end if;
    end for;
    regular := count == m;
    if regular and m > 0 then
      (pivots,selected) := QR.pivots(selected);
      least := T.scaleEntry(T.rankThreshold(m,m,epsilon,1.0),pivots[1]);
      for k in 1:m loop
        regular := pivots[k] > least;
        if not regular then
          break;
        end if;
      end for;
    end if;
  end fullRank;

  function independent "Prefer an unscaled basis and keep its prefix if a weighted retry is necessary"
    input Real A[:,:];
    input Real weighted[size(A,1),size(A,2)];
    input Real shares[size(A,2)];
    input Integer policy[size(A,2)] "Negative required, zero excluded, positive priorities taken in ascending order";
    input Boolean tryWeighted;
    output Boolean free[size(A,2)] "Columns left independent when accepted";
    output Boolean finite;
    output Boolean accepted;
  protected
    Real epsilon = 2.220446049250313e-16;
    Integer order[size(A,2)];
    Real unit[size(A,2)];
    Real work[size(A,1),size(A,2)];
  algorithm
    order := fill(0,size(A,2));
    unit := fill(1.0,size(A,2));
    (order,work,finite,accepted) := extendBasis(A,unit,policy,order,epsilon);
    free := freeColumns(order);
    if accepted then
      accepted := fullRank(A,free,unit,epsilon);
    end if;
    if finite and not accepted and tryWeighted then
      (order,work,finite,accepted) := extendBasis(weighted,shares,policy,order,epsilon);
      free := freeColumns(order);
      if accepted then
        accepted := fullRank(weighted,free,shares,epsilon);
      end if;
    end if;
  end independent;
end ColumnBasis;
