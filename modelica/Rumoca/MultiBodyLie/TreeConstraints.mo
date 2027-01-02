// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package TreeConstraints "Constraint-space solves using a prepared tree inertia"
  import Inertia = Rumoca.LinearAlgebra.Sparse.TreeLDL;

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
    annotation(Documentation(info="<html>
<p>Pass the desired row values minus the free response <code>J*free</code>. For example,
a row that should end at zero with a free velocity of 2 m/s needs a residual of −2
m/s. Use machine epsilon for the evaluation precision.</p>
<p>If <code>ok</code> is false the solver found dependent rows.
<a href=\"modelica://Rumoca.MultiBodyLie.TreeConstraints.projectRedundant\">projectRedundant</a>
reports the rank and unsatisfied residuals.</p>
</html>"));
  end projectBilateral;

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
    (keep,rank) := Rumoca.LinearAlgebra.SymmetricMatrix.independentRows(delassus,epsilon);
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
    annotation(Documentation(info="<html>
<p>Provide the pre-impact generalized velocity and its projection into the contact
frames. Keep each group of three response columns in normal, first tangent, second
tangent order. Supply one friction coefficient per group.</p>
<p>Inspect <code>converged</code> before using the post-impact velocity. The second
result contains impulses, so interpreting it as a force requires a time interval.</p>
</html>"));
  end frictionalImpact;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.MultiBodyLie.TreeConstraints.response\">response</a>
computes the response columns M⁻¹Jᵀ and their projection J M⁻¹Jᵀ from a factored tree
mass matrix and constraint rows. Reuse these blocks for
<a href=\"modelica://Rumoca.MultiBodyLie.TreeConstraints.projectBilateral\">projectBilateral</a>
or
<a href=\"modelica://Rumoca.MultiBodyLie.TreeConstraints.frictionalImpact\">frictionalImpact</a>
while the mass matrix and rows stay fixed.</p>
</html>"));
end TreeConstraints;
