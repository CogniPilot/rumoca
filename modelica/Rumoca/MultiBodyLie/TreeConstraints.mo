// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package TreeConstraints "Constraint-space solves using a prepared tree inertia"
  import Inertia = Rumoca.MultiBodyLie.TreeInertia;

  function response "Assemble M^-1 J' and the symmetric Delassus matrix J M^-1 J' from an accepted factor"
    input Real lower[:];
    input Real inverseDiagonal[:];
    input Integer start[size(inverseDiagonal,1)+1];
    input Integer column[size(lower,1)];
    input Real jacobian[:,size(inverseDiagonal,1)];
    input Real inverseScale[size(inverseDiagonal,1)] = ones(size(inverseDiagonal,1))
      "Reciprocal equilibration scale, or ones for an unscaled factor";
    output Real motion[size(inverseDiagonal,1),size(jacobian,1)];
    output Real delassus[size(jacobian,1),size(jacobian,1)];
  algorithm
    motion := zeros(size(inverseDiagonal,1),size(jacobian,1));
    delassus := zeros(size(jacobian,1),size(jacobian,1));
    for row in 1:size(jacobian,1) loop
      motion[:,row] := Inertia.solveScaled(lower,jacobian[row,:],inverseDiagonal,inverseScale,start,column);
      for j in 1:row loop
        delassus[row,j] := jacobian[j,:]*motion[:,row];
        delassus[j,row] := delassus[row,j];
      end for;
    end for;
  end response;

  function projectBilateral "Enforce independent bilateral acceleration or velocity rows"
    input Real motion[:,:] "Generalized response columns from response";
    input Real delassus[size(motion,2),size(motion,2)];
    input Real free[size(motion,1)];
    input Real residual[size(motion,2)] "Requested row value minus J*free";
    input Real epsilon "Machine epsilon of the evaluation format";
    output Real corrected[size(motion,1)];
    output Real multiplier[size(motion,2)];
    output Boolean ok "False if the rows are dependent at the supplied precision";
  protected
    Integer rows = size(motion,2);
    Integer entries = div(size(motion,2)*(size(motion,2)+1),2);
    Integer parent[size(motion,2)] = {i-1 for i in 1:size(motion,2)};
    Integer start[size(motion,2)+1];
    Integer column[div(size(motion,2)*(size(motion,2)+1),2)];
    Real lower[div(size(motion,2)*(size(motion,2)+1),2)];
    Real inverseDiagonal[size(motion,2)];
    Real inverseScale[size(motion,2)];
  algorithm
    corrected := free;
    multiplier := zeros(rows);
    ok := true;
    if rows == 0 then
      return;
    end if;
    start := Inertia.rowStarts(parent);
    column := Inertia.columnIndices(parent,entries,start);
    (lower,inverseDiagonal,inverseScale,ok) := Inertia.factorScaled(
      Inertia.packLower(delassus,start,column),start,column,epsilon);
    if ok then
      multiplier := Inertia.solveScaled(lower,residual,inverseDiagonal,inverseScale,start,column);
      corrected := free+motion*multiplier;
    end if;
  end projectBilateral;

  function independentRows "Select a nonsingular principal submatrix of a positive semidefinite response"
    input Real delassus[:,:];
    input Real epsilon;
    output Boolean keep[size(delassus,1)];
    output Integer rank;
  protected
    Integer n=size(delassus,1);
    Integer pivot;
    Real work[size(delassus,1),size(delassus,1)];
    Real scale[size(delassus,1)];
    Real column[size(delassus,1)];
    Real best,roundoff;
  algorithm
    assert(size(delassus,2)==n,"Expected a square constraint response");
    work := delassus;
    rank := 0;
    keep := fill(false,n);
    // Translation and rotation can have very different units. Compare the
    // remaining response relative to each original row, with stable ties.
    // A change of world frame can leave roundoff on structurally zero
    // axes. Equilibrating those as real constraints would change the rank.
    roundoff := 0;
    for i in 1:n loop
      roundoff := max(roundoff,delassus[i,i]*(16*n*epsilon)^2);
    end for;
    for i in 1:n loop
      scale[i] := if delassus[i,i]>roundoff then 1/delassus[i,i] else 0;
    end for;
    for k in 1:n loop
      best := 16*n*epsilon;
      pivot := 0;
      for i in 1:n loop
        if not keep[i] and work[i,i]*scale[i]>best then
          best := work[i,i]*scale[i];
          pivot := i;
        end if;
      end for;
      if pivot==0 then
        break;
      end if;
      rank := rank+1;
      keep[pivot] := true;
      column := work[:,pivot]/sqrt(work[pivot,pivot]);
      work := work-outerProduct(column,column);
    end for;
  end independentRows;

  function projectRedundant "Reuse the bilateral solver after a rank-revealing pivot selection"
    input Real motion[:,:];
    input Real delassus[size(motion,2),size(motion,2)];
    input Real free[size(motion,1)];
    input Real residual[size(motion,2)];
    input Real epsilon;
    output Real corrected[size(motion,1)];
    output Integer rank;
    output Real remaining[size(motion,2)] "Unsatisfied rows including redundant ones";
  protected
    Integer n=size(motion,2);
    Boolean keep[size(motion,2)],ok;
    Real selected[size(motion,2),size(motion,2)];
    Real rhs[size(motion,2)],reaction[size(motion,2)];
  algorithm
    (keep,rank) := independentRows(delassus,epsilon);
    selected := delassus;
    rhs := residual;
    for i in 1:n loop
      if not keep[i] then
        selected[i,:] := zeros(n);
        selected[:,i] := zeros(n);
        selected[i,i] := 1;
        rhs[i] := 0;
      end if;
    end for;
    (corrected,reaction,ok) := projectBilateral(motion,selected,free,rhs,epsilon);
    assert(ok,"Independent constraint response failed the scaled inertia check");
    remaining := residual-delassus*reaction;
  end projectRedundant;

  function frictionalImpact "Minimize post-impact kinetic energy over coupled elliptic friction cones"
    input Real motion[:,:] "Generalized response columns in normal, tangent1, tangent2 order per contact";
    input Real delassus[size(motion,2),size(motion,2)];
    input Real free[size(motion,1)] "Pre-impact generalized velocity";
    input Real contactVelocity[size(motion,2)] "Pre-impact J*free";
    input Real mu[div(size(motion,2),3)] "Friction coefficient per contact";
    input Rumoca.Optimization.SolverSettings settings = Rumoca.Optimization.SolverSettings();
    output Real velocity[size(motion,1)];
    output Real impulse[size(motion,2)];
    output Boolean converged;
  algorithm
    assert(size(motion,2) == 3*size(mu,1),"Expected three constraint rows per contact");
    (impulse,,,,converged) := Rumoca.Optimization.frictionConeQP(mu,delassus,contactVelocity,settings=settings);
    if not converged then
      impulse := zeros(size(motion,2));
    end if;
    velocity := free+motion*impulse;
  end frictionalImpact;
end TreeConstraints;
