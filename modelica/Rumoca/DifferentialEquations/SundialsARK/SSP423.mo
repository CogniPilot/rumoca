// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package SSP423 "Order-3 additive Runge–Kutta method with an order-2 embedding"
  constant Real eA[4,4] = [
    0,0,0,0;
    0.5,0,0,0;
    0.5,0.5,0,0;
    0.16666666666666666,0.16666666666666666,0.16666666666666666,0];
  constant Real eC[4] = {0,0.5,1,0.5};
  constant Real eB[4] = {0.16666666666666666,0.16666666666666666,0.16666666666666666,0.5};
  constant Real eD[4] = {0.25,0.25,0.25,0.25};
  constant Real iA[4,4] = [
    0,0,0,0;
    0.064133478491541,0.435866521508459,0,0;
    0.3964116613974677,0.1677218170940733,0.435866521508459,0;
    -0.4983861260648406,1.3860128578277058,-0.823493253271324,0.435866521508459];
  constant Real iC[4] = {0,0.5,1,0.5};
  constant Real iB[4] = {0.16666666666666666,0.16666666666666666,0.16666666666666666,0.5};
  constant Real iD[4] = {0.25,0.25,0.25,0.25};
  constant Integer embeddedOrder = 2;

  function step "Advance one accepted SSP423 step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_SSP_ERK_4_2_3</code> and
<code>ARKODE_ESDIRK_4_2_3</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end SSP423;
