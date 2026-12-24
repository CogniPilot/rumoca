// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function implicitStage "Solve a shifted derivative equation with bounded chord iteration"
  input RightHandSide f;
  input Real t(unit="s");
  input Real base[:];
  input Real guess[size(base,1)];
  input Real scale;
  input Real iterationMatrix[size(base,1),size(base,1)];
  input Real tolerance[size(base,1)] "Positive stage residual tolerances";
  input Integer maxIterations(min=1)=8;
  output Real candidate[size(base,1)];
  output Real rate[size(base,1)];
  output Boolean converged;
protected
  Real residual[size(base,1)];
  Real correction[size(base,1),1], rhs[size(base,1),1];
  Boolean solved;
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
    rhs[:,1] := -residual;
    (correction,solved) := Rumoca.LinearAlgebra.solve(iterationMatrix,rhs,0);
    if not solved then
      break;
    end if;
    candidate := candidate + correction[:,1];
  end for;
  candidate := guess;
  rate := zeros(size(base,1));
  annotation (Documentation(info="<html>
<p>Solve the shifted residual
<code>candidate - base - scale*f(t,candidate)</code> with bounded chord
iterations using the caller's iteration matrix. Convergence is based on
the current residual and the supplied positive componentwise tolerances.</p>
</html>"));
end implicitStage;
