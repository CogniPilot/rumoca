// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package Rosenbrock2 "Second-order, two-stage Rosenbrock-W integration"
  constant Real gamma = 1 + 1/sqrt(2);

  function trial "Advance one linearly implicit trial with a supplied state Jacobian"
    input RightHandSide f;
    input Real t(unit="s"), x[:], h(unit="s");
    input Real first[size(x,1)], J[size(x,1),size(x,1)];
    input Real partialTime[size(x,1)] = zeros(size(x,1))
      "Partial derivative of f with respect to time at fixed x, zero for autonomous systems";
    output Real xNext[size(x,1)], error[size(x,1)];
    output Boolean solved;
  protected
    Real matrix[size(x,1),size(x,1)], rhs[size(x,1),1], k1[size(x,1),1], k2[size(x,1),1];
    Real predictor[size(x,1)], shift[size(x,1)], stageRate[size(x,1)];
    Integer pivots[size(x,1)];
  algorithm
    xNext := x;
    error := zeros(size(x,1));
    // For the augmented equation time' = 1 the two time stages are +1
    // and -1. Eliminate that row and apply both shifts with the same LU.
    (matrix,pivots,solved) := Rumoca.LinearAlgebra.factorDense(identity(size(x,1)) - (gamma*h)*J,0);
    if solved then
      shift := (gamma*h)*partialTime;
      rhs[:,1] := first + shift;
      k1 := Rumoca.LinearAlgebra.solveFactoredDense(matrix,pivots,rhs);
      predictor := x + h*k1[:,1];
      stageRate := f(t+h,predictor);
      rhs[:,1] := stageRate - 2*k1[:,1] - shift;
      k2 := Rumoca.LinearAlgebra.solveFactoredDense(matrix,pivots,rhs);
      xNext := x + h*(1.5*k1[:,1] + 0.5*k2[:,1]);
      error := 0.5*h*(k1[:,1] + k2[:,1]);
    end if;
  end trial;

  function step "Advance one accepted Rosenbrock2 step with an embedded first-order estimate"
    extends AcceptedStep;
    input RightHandSideJacobian linearize;
    input Real partialTime[size(x,1)] = zeros(size(x,1))
      "Partial derivative of f with respect to time at fixed x, zero for autonomous systems";
  protected
    Real first[size(x,1)], J[size(x,1),size(x,1)], error[size(x,1)];
    Real trialSize, norm;
    Boolean solved;
  algorithm
    xNext := x;
    acceptedStep := 0;
    suggestedStep := h;
    dense := zeros(size(x,1),4);
    endDerivative := zeros(size(x,1));
    endDerivativeAvailable := false;
    if size(x,1) == 0 or not (t+h > t and rtol >= 0 and min(atol) > 0) then
      return;
    end if;
    first := if reuseStartDerivative then startDerivative else f(t,x);
    J := linearize(t,x);
    for attempt in 1:maxTrials loop
      trialSize := suggestedStep;
      if not (t+trialSize > t) then
        break;
      end if;
      (xNext,error,solved) := trial(f,t,x,trialSize,first,J,partialTime);
      norm := if solved then errorNorm(error,x,xNext,atol,rtol) else 1e300;
      suggestedStep := trialSize*(if norm == 0 then 4 else min(4,max(0.2,0.9/sqrt(norm))));
      if norm <= 1 then
        acceptedStep := trialSize;
        endDerivative := f(t+trialSize,xNext);
        endDerivativeAvailable := true;
        dense := hermiteStep(x,xNext,first,endDerivative,trialSize);
        return;
      end if;
    end for;
    xNext := x;
  end step;

  annotation(Documentation(info="<html><p>Verwer, Spee, Blom and Hundsdorfer (1999),
    <a href='https://doi.org/10.1137/S1064827597326651'>A second-order Rosenbrock method</a>,
    equations 3.2–3.4. The embedded first-order estimate uses the same first stage.</p>
    <p>For a time-dependent right-hand side pass its partial time derivative at
    the start of the step. This includes the time column of the augmented
    Jacobian in the two stages and the embedded error estimate.</p></html>"));
end Rosenbrock2;
