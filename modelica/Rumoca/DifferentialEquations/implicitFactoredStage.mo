// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function implicitFactoredStage "Solve a shifted derivative equation with bounded chord iteration"
  input RightHandSide f;
  input Real t(unit="s");
  input Real base[:];
  input Real guess[size(base,1)];
  input Real scale;
  input Real LU[size(base,1),size(base,1)];
  input Integer pivots[size(base,1)];
  input Boolean acceptedFactors;
  input Real tolerance[size(base,1)] "Positive stage residual tolerances";
  input Integer maxIterations(min=1)=8;
  output Real candidate[size(base,1)];
  output Real rate[size(base,1)];
  output Boolean converged;
protected
  Real residual[size(base,1)];
  Real correction[size(base,1),1], rhs[size(base,1),1];
algorithm
  candidate := guess;
  rate := zeros(size(base,1));
  converged := false;
  for iteration in 1:maxIterations loop
    rate := f(t,candidate);
    residual := shiftedResidual(candidate,base,rate,scale);
    if errorNorm(residual,base,candidate,tolerance,0) <= 1 then
      converged := true;
      return;
    end if;
    if not acceptedFactors then
      break;
    end if;
    rhs[:,1] := -residual;
    correction := Rumoca.LinearAlgebra.solveFactoredDense(LU,pivots,rhs);
    candidate := candidate + correction[:,1];
  end for;
  candidate := guess;
  rate := zeros(size(base,1));
  annotation (Documentation(info="<html>
<p>Solve the shifted derivative residual with a reusable LU factorization.
The factors and row exchanges belong to the caller's iteration matrix for
this stage shift. Convergence uses the residual of the returned candidate.</p>
</html>"));
end implicitFactoredStage;
