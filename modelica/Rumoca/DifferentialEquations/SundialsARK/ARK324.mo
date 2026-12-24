// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package ARK324 "Order-3 additive Runge–Kutta method with an order-2 embedding"
  constant Real eA[4,4] = [
    0,0,0,0;
    0.871733043016918,0,0,0;
    0.5275890119763004,0.0724109880236996,0,0;
    0.3990960076760701,-0.4375576546135194,1.0384616469374492,0];
  constant Real eC[4] = {0,0.871733043016918,0.6,1};
  constant Real eB[4] = {0.18764102434672383,-0.595297473576955,0.9717899277217721,0.435866521508459};
  constant Real eD[4] = {0.21474028622338914,-0.4851622638849391,0.8687250025203875,0.4016969751411624};
  constant Real iA[4,4] = [
    0,0,0,0;
    0.435866521508459,0.435866521508459,0,0;
    0.2576482460664272,-0.09351476757488625,0.435866521508459,0;
    0.18764102434672383,-0.595297473576955,0.9717899277217721,0.435866521508459];
  constant Real iC[4] = {0,0.871733043016918,0.6,1};
  constant Real iB[4] = {0.18764102434672383,-0.595297473576955,0.9717899277217721,0.435866521508459};
  constant Real iD[4] = {0.21474028622338914,-0.4851622638849391,0.8687250025203875,0.4016969751411624};
  constant Integer embeddedOrder = 2;

  function step "Advance one accepted ARK324 step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_ARK324L2SA_ERK_4_2_3</code> and
<code>ARKODE_ARK324L2SA_DIRK_4_2_3</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end ARK324;
