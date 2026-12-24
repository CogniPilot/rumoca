// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function diagonalTrial "Run all stages of a stiffly accurate explicit-first SDIRK step"
  input RightHandSide f;
  input Real t(unit="s"), x[:], h(unit="s");
  input Real first[size(x,1)], J[size(x,1),size(x,1)], tolerance[size(x,1)];
  input Real a[:,size(a,1)], c[size(a,1)], d[size(a,1)];
  input Boolean smoothError "Apply the implicit matrix to the embedded error estimate";
  output Real candidate[size(x,1)], error[size(x,1)], finalRate[size(x,1)];
  output Boolean converged;
protected
  Real k[size(a,1),size(x,1)], base[size(x,1)], guess[size(x,1)];
  Real iterationMatrix[size(x,1),size(x,1)], smoothed[size(x,1),1], rhs[size(x,1),1];
  Real scale;
algorithm
  k := zeros(size(a,1),size(x,1));
  k[1,:] := first;
  candidate := x;
  error := zeros(size(x,1));
  finalRate := first;
  converged := false;
  scale := h*a[2,2];
  iterationMatrix := identity(size(x,1))-scale*J;
  for i in 2:size(a,1) loop
    base := x;
    for j in 1:i-1 loop
      base := base + (h*a[i,j])*k[j,:];
    end for;
    guess := base + scale*k[i-1,:];
    (candidate,finalRate,converged) := implicitStage(f,t+h*c[i],base,guess,scale,
      iterationMatrix,tolerance);
    if not converged then
      return;
    end if;
    k[i,:] := finalRate;
  end for;
  error := h*(d*k);
  if smoothError then
    rhs[:,1] := error;
    (smoothed,converged) := Rumoca.LinearAlgebra.solve(iterationMatrix,rhs,0);
    error := smoothed[:,1];
  end if;
  annotation (Documentation(info="<html>
<p>Evaluate a stiffly accurate explicit-first tableau with a common
diagonal coefficient. When requested, solve the shifted linear system
against the embedded error to obtain the smoothed estimate. Check
<code>converged</code> before using the candidate.</p>
</html>"));
end diagonalTrial;
