// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package ARS222 "Order-2 additive Runge–Kutta method with an order-1 embedding"
  constant Real eA[3,3] = [
    0,0,0;
    0.2928932188134525,0,0;
    -0.7071067811865476,1.7071067811865475,0];
  constant Real eC[3] = {0,0.2928932188134525,1};
  constant Real eB[3] = {-0.7071067811865476,1.7071067811865475,0};
  constant Real eD[3] = {0,0.6,0.4};
  constant Real iA[3,3] = [
    0,0,0;
    0,0.2928932188134525,0;
    0,0.7071067811865475,0.2928932188134525];
  constant Real iC[3] = {0,0.2928932188134525,1};
  constant Real iB[3] = {0,0.7071067811865475,0.2928932188134525};
  constant Real iD[3] = {0,0.6,0.4};
  constant Integer embeddedOrder = 1;

  function step "Advance one accepted ARS222 step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_ARS222_ERK_3_1_2</code> and
<code>ARKODE_ARS222_ESDIRK_3_1_2</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end ARS222;
