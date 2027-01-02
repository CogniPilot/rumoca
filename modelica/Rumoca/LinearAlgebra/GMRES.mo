// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package GMRES "Restarted generalized minimal residual iteration with a matrix-free operator"
  import T = Rumoca.LinearAlgebra.Transformations;

  function defaults "Relative tolerance, maximum basis size and restart budget for adjoints"
    output Real tolerance;
    output Integer restart;
    output Integer cycles;
  algorithm
    // Short restarts can stall on steady residual transposes. The driver
    // only needs as many vectors as the dimension of the operator.
    tolerance := 1e-10;
    restart := 400;
    cycles := 8;
  end defaults;

  function length "Euclidean length with a finite check on every argument"
    input Real vector[:];
    output Real magnitude;
    output Boolean valid;
  algorithm
    magnitude := 0;
    valid := true;
    for i in 1:size(vector,1) loop
      valid := valid and T.finite(vector[i]);
      magnitude := T.extendNorm(magnitude,vector[i]);
    end for;
    valid := valid and T.finite(magnitude);
  end length;

  function residual "Check b - A*x and supply the normalized first vector on restart"
    input Real b[:];
    input Real product[size(b,1)];
    input Real reference "Nonzero norm of the right hand side";
    input Real tolerance;
    input Boolean finalCheck;
    output Real basis[size(b,1)];
    output Real beta;
    output Real relative;
    output Boolean converged;
    output Boolean valid;
  algorithm
    basis := fill(0.0,size(b,1));
    for i in 1:size(b,1) loop
      basis[i] := b[i]-product[i];
    end for;
    (beta,valid) := length(basis);
    relative := if reference > 0 then beta/reference else 0;
    valid := valid and reference > 0 and T.finite(reference) and (not finalCheck or T.finite(relative));
    converged := valid and (if finalCheck then relative <= max(tolerance,1e-8) else beta <= tolerance*reference);
    if valid and not converged and not finalCheck then
      for i in 1:size(b,1) loop
        basis[i] := T.multiplier(basis[i],beta);
      end for;
    end if;
  end residual;

  function arnoldi "Project A*v[k], triangularize its column and rotate the residual"
    input Real basis[:,:] "Orthonormal columns v[1] through v[k]";
    input Real product[size(basis,1)];
    input Real previous[2,:] "One plane rotation per finished column and a spare entry";
    input Real rhs[size(previous,2)] "Rotated least squares right hand side";
    input Real reference;
    input Real tolerance;
    output Real direction[size(basis,1)];
    output Real rotations[2,size(previous,2)];
    output Real g[size(previous,2)];
    output Real column[size(previous,2)];
    output Boolean complete "Confirm against the operator before accepting";
    output Boolean valid;
  protected
    Integer k = size(basis,2);
    Real projection;
    Real columnNorm;
    Real radius;
    Real subdiagonal;
    Real rotated[2];
    Real pair[2];
  algorithm
    direction := product;
    rotations := previous;
    g := rhs;
    column := fill(0.0,size(previous,2));
    columnNorm := 0;
    // Modified Gram-Schmidt. Use each updated vector for the next projection.
    for j in 1:k loop
      projection := -0.0;
      for i in 1:size(basis,1) loop
        projection := T.accumulate(projection,direction[i],basis[i,j]);
      end for;
      column[j] := projection;
      columnNorm := T.extendNorm(columnNorm,projection);
      for i in 1:size(basis,1) loop
        direction[i] := T.eliminate(direction[i],projection,basis[i,j]);
      end for;
    end for;
    (subdiagonal,valid) := length(direction);
    for j in 1:k-1 loop
      pair := {column[j],column[j+1]};
      rotated := T.rotatePair(pair,{rotations[1,j],rotations[2,j]});
      column[j] := rotated[1];
      column[j+1] := rotated[2];
    end for;
    // The second entry is the signed sine for the shared rotation convention.
    radius := T.extendNorm(abs(column[k]),subdiagonal);
    valid := valid and T.finite(radius);
    rotations[1,k] := if subdiagonal == 0 or not valid then 1 else column[k]/radius;
    rotations[2,k] := if subdiagonal == 0 or not valid then 0 else -subdiagonal/radius;
    pair := {rotations[1,k],rotations[2,k]};
    rotated := T.rotatePair({column[k],subdiagonal},pair);
    column[k] := rotated[1];
    rotated := T.rotatePair({g[k],0.0},pair);
    g[k] := rotated[1];
    g[k+1] := rotated[2];
    // Happy breakdown compares the orthogonal remainder with the
    // projected part of the same A*v. Rescaling A must preserve the test.
    complete := abs(g[k+1])/reference <= tolerance or
      subdiagonal <= 2.220446049250313e-16*columnNorm;
    if valid and not complete then
      for i in 1:size(basis,1) loop
        direction[i] := T.multiplier(direction[i],subdiagonal);
      end for;
    end if;
  end arnoldi;

  function correct "Back substitute the rotated system and apply the Krylov correction"
    input Real basis[:,:];
    input Real rhs[:];
    input Real upper[size(rhs,1),size(basis,2)];
    input Real guess[size(basis,1)];
    output Real solution[size(basis,1)];
    output Real coefficients[size(basis,2)];
    output Boolean valid;
  protected
    Integer k = size(basis,2);
    Real pivot;
    Real value;
  algorithm
    solution := guess;
    coefficients := fill(0.0,k);
    valid := true;
    for i in k:-1:1 loop
      value := rhs[i];
      for j in i+1:k loop
        value := T.eliminate(value,upper[i,j],coefficients[j]);
      end for;
      pivot := upper[i,i];
      valid := valid and T.finite(pivot) and pivot <> 0;
      coefficients[i] := if valid then value/pivot else 0;
      valid := valid and T.finite(coefficients[i]);
    end for;
    if valid then
      for j in 1:k loop
        for i in 1:size(basis,1) loop
          solution[i] := T.accumulate(solution[i],coefficients[j],basis[i,j]);
        end for;
      end for;
    end if;
  end correct;
  annotation(Documentation(info="<html>
<p>These functions support a restarted iterative linear solve. The caller computes
matrix-vector products. Pass the current product and a nonzero right-hand-side norm to
<a href=\"modelica://Rumoca.LinearAlgebra.GMRES.residual\">residual</a>. Check validity
separately from convergence before using the normalized basis vector for another
cycle.</p>
</html>"));
end GMRES;
