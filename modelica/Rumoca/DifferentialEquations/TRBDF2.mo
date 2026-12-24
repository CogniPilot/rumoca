// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package TRBDF2 "Second-order trapezoidal and backward differentiation formula"
  constant Real gamma = 1 - 1/sqrt(2);
  constant Real w = 1/(2*sqrt(2));
  constant Real a[3,3] = [0,0,0; gamma,gamma,0; w,w,gamma];
  constant Real c[3] = {0,2*gamma,1};
  constant Real d[3] = {w-(1-w)/3,-1/3,2*gamma/3};

  function step "Advance by one accepted TR-BDF2 step"
    extends AcceptedStep;
    input RightHandSideJacobian linearize;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) := diagonalStep(
      f,t,x,h,atol,rtol,maxTrials,startDerivative,reuseStartDerivative,linearize,a,c,d,3,true);
  end step;

  annotation(Documentation(info="<html><p>Hosea and Shampine (1996),
    <a href='https://doi.org/10.1016/0168-9274(95)00115-8'>Analysis and implementation of TR-BDF2</a>.</p></html>"));
end TRBDF2;
