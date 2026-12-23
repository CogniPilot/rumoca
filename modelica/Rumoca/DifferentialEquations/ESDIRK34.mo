// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package ESDIRK34 "Third-order stiffly accurate integration with an embedded fourth-order formula"
  constant Real gamma = 0.43586652150845899942;
  constant Real a[4,4] = [
    0,0,0,0;
    gamma,gamma,0,0;
    0.14073777472470619619,-0.1083655513813208000,gamma,0;
    0.10239940061991099768,-0.3768784522555561061,0.83861253012718610911,gamma];
  constant Real c[4] = {0,2*gamma,0.46823874485184439565,1};
  constant Real d[4] = {-0.05462549724041393942,-0.49420889362599495480,
    0.22193449973506464477,0.32689989113134424957};

  function step "Advance by one accepted ESDIRK34 step"
    extends AcceptedStep;
    input RightHandSideJacobian linearize;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) := diagonalStep(
      f,t,x,h,atol,rtol,maxTrials,startDerivative,reuseStartDerivative,linearize,a,c,d,4,false);
  end step;

  annotation(Documentation(info="<html><p>Jørgensen, Kristensen and Thomsen,
    <a href='https://arxiv.org/abs/1803.01613'>A family of ESDIRK integration methods</a>, table 3.1.</p></html>"));
end ESDIRK34;
