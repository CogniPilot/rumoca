// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package SSP312 "Order-2 additive Runge–Kutta method with an order-1 embedding"
  constant Real eA[3,3] = [
    0,0,0;
    0.5,0,0;
    0.5,0.5,0];
  constant Real eC[3] = {0,0.5,1};
  constant Real eB[3] = {0.3333333333333333,0.3333333333333333,0.3333333333333333};
  constant Real eD[3] = {0.4444444444444444,0.3333333333333333,0.2222222222222222};
  constant Real iA[3,3] = [
    0.25,0,0;
    0,0.25,0;
    0.3333333333333333,0.3333333333333333,0.3333333333333333];
  constant Real iC[3] = {0.25,0.25,1};
  constant Real iB[3] = {0.3333333333333333,0.3333333333333333,0.3333333333333333};
  constant Real iD[3] = {0.23333333333333334,0.3333333333333333,0.43333333333333335};
  constant Integer embeddedOrder = 1;

  function step "Advance one accepted SSP312 step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_SSP_ERK_3_1_2</code> and
<code>ARKODE_SSP_DIRK_3_1_2</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end SSP312;
