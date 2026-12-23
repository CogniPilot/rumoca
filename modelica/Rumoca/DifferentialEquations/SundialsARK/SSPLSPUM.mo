// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package SSPLSPUM "Order-2 additive Runge–Kutta method with an order-1 embedding"
  constant Real eA[3,3] = [
    0,0,0;
    0.8333333333333334,0,0;
    0.4583333333333333,0.4583333333333333,0];
  constant Real eC[3] = {0,0.8333333333333334,0.9166666666666666};
  constant Real eB[3] = {0.43636363636363634,0.2,0.36363636363636365};
  constant Real eD[3] = {0.43160569105691055,0.1971821877309682,0.3712121212121212};
  constant Real iA[3,3] = [
    0.18181818181818182,0,0;
    0.44372294372294374,0.18181818181818182,0;
    0.44004329004329007,0.19090909090909092,0.18181818181818182];
  constant Real iC[3] = {0.18181818181818182,0.6255411255411255,0.8127705627705628};
  constant Real iB[3] = {0.43636363636363634,0.2,0.36363636363636365};
  constant Real iD[3] = {0.43160569105691055,0.1971821877309682,0.3712121212121212};
  constant Integer embeddedOrder = 1;

  function step "Advance one accepted SSPLSPUM step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_SSP_LSPUM_ERK_3_1_2</code> and
<code>ARKODE_SSP_LSPUM_SDIRK_3_1_2</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end SSPLSPUM;
