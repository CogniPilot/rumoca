// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package GKC21 "Order-2 additive Runge–Kutta method with an order-1 embedding"
  constant Real eA[3,3] = [
    0,0,0;
    0.585786437626905,0,0;
    0.028595479208968322,0.9714045207910317,0];
  constant Real eC[3] = {0,0.585786437626905,1};
  constant Real eB[3] = {0.3535533905932738,0.3535533905932738,0.2928932188134525};
  constant Real eD[3] = {0.32322330470336313,0.32322330470336313,0.3535533905932738};
  constant Real iA[3,3] = [
    0,0,0;
    0.2928932188134525,0.2928932188134525,0;
    0.3535533905932738,0.3535533905932738,0.2928932188134525];
  constant Real iC[3] = {0,0.585786437626905,1};
  constant Real iB[3] = {0.3535533905932738,0.3535533905932738,0.2928932188134525};
  constant Real iD[3] = {0.32322330470336313,0.32322330470336313,0.3535533905932738};
  constant Integer embeddedOrder = 1;

  function step "Advance one accepted GKC21 step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_GKC21_ERK_3_1_2</code> and
<code>ARKODE_GKC21_ESDIRK_3_1_2</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end GKC21;
