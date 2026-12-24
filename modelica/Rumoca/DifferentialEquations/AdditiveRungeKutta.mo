// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package AdditiveRungeKutta "Embedded additive explicit–implicit Runge–Kutta methods"

  partial function SplitStep "Accepted step for a split right-hand side"
    extends AcceptedStep;
    input RightHandSide implicitRhs "Implicit derivative contribution";
    input RightHandSideJacobian linearize "State Jacobian of the implicit contribution";
    input Integer maxNewtonIterations(min=1)=8 "Maximum residual evaluations per implicit stage";
    annotation (Documentation(info="<html>
<p>The differential equation is the sum of <code>f</code> and
<code>implicitRhs</code>. Supply a Jacobian of <code>implicitRhs</code> only.
The optional <code>startDerivative</code> and the returned
<code>endDerivative</code> represent the sum. They do not replace the
separate stage derivatives.</p>
</html>"));
  end SplitStep;

  function trial "Evaluate an additive Runge–Kutta tableau at a fixed step size"
    input RightHandSide explicitRhs "Explicit derivative contribution";
    input RightHandSide implicitRhs "Implicit derivative contribution";
    input Real t(unit="s") "Initial time";
    input Real x[:] "Initial state";
    input Real h(unit="s") "Trial duration";
    input Real J[size(x,1),size(x,1)] "State Jacobian of the implicit contribution";
    input Real stageTolerance[size(x,1)] "Positive absolute residual tolerances";
    input Real explicitA[:,size(explicitA,1)] "Strictly lower triangular explicit coefficients";
    input Real implicitA[size(explicitA,1),size(explicitA,1)] "Lower triangular implicit coefficients";
    input Real explicitC[size(explicitA,1)] "Explicit stage time fractions";
    input Real implicitC[size(explicitA,1)] "Implicit stage time fractions";
    input Real explicitB[size(explicitA,1)] "Main explicit weights";
    input Real implicitB[size(explicitA,1)] "Main implicit weights";
    input Real explicitD[size(explicitA,1)] "Main minus embedded explicit weights";
    input Real implicitD[size(explicitA,1)] "Main minus embedded implicit weights";
    input Integer maxNewtonIterations(min=1)=8 "Maximum residual evaluations per implicit stage";
    output Real candidate[size(x,1)] "Candidate endpoint, or the initial state on stage failure";
    output Real error[size(x,1)] "Main minus embedded endpoint estimate";
    output Boolean converged "All implicit stages met the residual tolerances";
  protected
    Real kE[size(explicitA,1),size(x,1)] "Explicit stage rates";
    Real kI[size(explicitA,1),size(x,1)] "Implicit stage rates";
    Real base[size(x,1)], stage[size(x,1)], guess[size(x,1)];
    Real LU[size(x,1),size(x,1)] "Factors of the current shifted Jacobian";
    Integer pivots[size(x,1)];
    Real scale, factorScale;
    Boolean haveFactors, acceptedFactors;
  algorithm
    candidate := x;
    error := zeros(size(x,1));
    converged := false;
    if size(x,1)==0 or size(explicitA,1)==0 or maxNewtonIterations<1 then
      return;
    end if;
    if not (h > 0 and t+h > t and min(stageTolerance) > 0) then
      return;
    end if;
    kE := zeros(size(explicitA,1),size(x,1));
    kI := zeros(size(explicitA,1),size(x,1));
    LU := zeros(size(x,1),size(x,1));
    pivots := fill(1,size(x,1));
    factorScale := 0;
    haveFactors := false;
    acceptedFactors := false;
    for i in 1:size(explicitA,1) loop
      base := x;
      for j in 1:i-1 loop
        base := base + (h*explicitA[i,j])*kE[j,:] + (h*implicitA[i,j])*kI[j,:];
      end for;
      scale := h*implicitA[i,i];
      if scale == 0 then
        stage := base;
        kI[i,:] := implicitRhs(t+h*implicitC[i],stage);
      else
        if not haveFactors or scale <> factorScale then
          (LU,pivots,acceptedFactors) := Rumoca.LinearAlgebra.factorDense(
            identity(size(x,1))-scale*J,0);
          haveFactors := true;
          factorScale := scale;
        end if;
        guess := if i == 1 then base else base + scale*kI[i-1,:];
        (stage,kI[i,:],converged) := implicitFactoredStage(
          implicitRhs,t+h*implicitC[i],base,guess,scale,LU,pivots,
          acceptedFactors,stageTolerance,maxNewtonIterations);
        if not converged then
          return;
        end if;
      end if;
      kE[i,:] := explicitRhs(t+h*explicitC[i],stage);
    end for;
    candidate := x + h*(explicitB*kE + implicitB*kI);
    error := h*(explicitD*kE + implicitD*kI);
    converged := true;
    annotation (Documentation(info="<html>
<p>Evaluate both partitions at the stage state. Each partition uses the
abscissae from its own tableau. Solve the diagonal implicit shift with
<a href='modelica://Rumoca.DifferentialEquations.implicitFactoredStage'>a chord iteration</a>
and reuse the factorization while the diagonal shift is unchanged.</p>
<p>Supply compatible explicit and diagonally implicit tableaux with a common
stage count. For a single partition, use a zero contribution and a zero
tableau for the other part. Time, state, and matrix data remain in the
caller's coordinate system.</p>
</html>"));
  end trial;

  function step "Advance one accepted step with an embedded additive method"
    extends SplitStep;
    input Real explicitA[:,size(explicitA,1)] "Explicit stage matrix";
    input Real implicitA[size(explicitA,1),size(explicitA,1)] "Implicit stage matrix";
    input Real explicitC[size(explicitA,1)] "Explicit stage time fractions";
    input Real implicitC[size(explicitA,1)] "Implicit stage time fractions";
    input Real explicitB[size(explicitA,1)] "Main explicit weights";
    input Real implicitB[size(explicitA,1)] "Main implicit weights";
    input Real explicitD[size(explicitA,1)] "Main minus embedded explicit weights";
    input Real implicitD[size(explicitA,1)] "Main minus embedded implicit weights";
    input Integer errorOrder(min=1) "Power of the step duration in the leading local error estimate";
  protected
    Real J[size(x,1),size(x,1)], tolerance[size(x,1)], error[size(x,1)];
    Real first[size(x,1)], width, norm;
    Boolean converged;
  algorithm
    xNext := x;
    acceptedStep := 0;
    suggestedStep := h;
    dense := zeros(size(x,1),4);
    endDerivative := zeros(size(x,1));
    endDerivativeAvailable := false;
    if size(x,1)==0 or size(explicitA,1)==0 or errorOrder<1 or maxTrials<1
        or maxNewtonIterations<1 or not (h>0 and t+h>t and rtol>=0) then
      return;
    end if;
    if not (min(atol)>0) then
      return;
    end if;
    J := linearize(t,x);
    tolerance := 0.01*(atol+rtol*abs(x));
    for attempt in 1:maxTrials loop
      width := suggestedStep;
      if not (t+width>t) then
        break;
      end if;
      (xNext,error,converged) := trial(f,implicitRhs,t,x,width,J,tolerance,
        explicitA,implicitA,explicitC,implicitC,explicitB,implicitB,
        explicitD,implicitD,maxNewtonIterations);
      norm := if converged then errorNorm(error,x,xNext,atol,rtol) else 1e300;
      suggestedStep := width*(if not converged then 0.5 else if norm==0 then 4
        else min(4,max(0.2,0.9*norm^(-1.0/errorOrder))));
      if norm<=1 then
        acceptedStep := width;
        first := if reuseStartDerivative then startDerivative else f(t,x)+implicitRhs(t,x);
        endDerivative := f(t+width,xNext)+implicitRhs(t+width,xNext);
        endDerivativeAvailable := true;
        dense := hermiteStep(x,xNext,first,endDerivative,width);
        return;
      end if;
    end for;
    xNext := x;
    annotation (Documentation(info="<html>
<p>Accept a trial when the largest componentwise scaled embedded error is
at most one. Each retry starts at the original time and state. A failed
stage halves the trial duration. The accepted step has a cubic Hermite
continuous extension with the summed endpoint derivatives.</p>
<p>The Jacobian is frozen at the start coordinate for all trial stages.
The caller supplies the maximum duration, including any scheduled event
boundary, and decides when to commit the endpoint.</p>
</html>"));
  end step;

  annotation (Documentation(info="<html>
<p>Apply an explicit Runge–Kutta tableau and a diagonally implicit
Runge–Kutta tableau to two additive contributions to the same ordinary
differential equation. Use <a href='modelica://Rumoca.DifferentialEquations.AdditiveRungeKutta.trial'>trial</a>
for a fixed duration or
<a href='modelica://Rumoca.DifferentialEquations.AdditiveRungeKutta.step'>step</a>
for an embedded tableau with adaptive retry.</p>
<p>Reference. Kennedy and Carpenter,
<a href='https://doi.org/10.1016/S0168-9274(02)00138-1'>Additive Runge–Kutta schemes for convection–diffusion–reaction equations</a>.</p>
</html>"));
end AdditiveRungeKutta;
