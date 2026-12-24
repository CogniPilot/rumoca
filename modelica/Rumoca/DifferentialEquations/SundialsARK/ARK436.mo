// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package ARK436 "Order-4 additive Runge–Kutta method with an order-3 embedding"
  constant Real eA[6,6] = [
    0,0,0,0,0,0;
    0.5,0,0,0,0,0;
    0.221776,0.110224,0,0,0,0;
    -0.04884659515311858,-0.177720652326401,0.8465672474795196,0,0,0;
    -0.15541685842491548,-0.3567050098221991,1.0587258798684427,0.30339598837867193,0,0;
    0.20142435067267633,0.008742057842904185,0.15993995707168115,0.4038290605220775,0.22606457389066084,0];
  constant Real eC[6] = {0,0.5,0.332,0.62,0.85,1};
  constant Real eB[6] = {0.15791629516167136,0,0.18675894052400077,0.6805652953093346,-0.27524053099500667,0.25};
  constant Real eD[6] = {0.15471180076321217,0,0.18920519166068023,0.7020453712289219,-0.3191873990635791,0.27322503541076487};
  constant Real iA[6,6] = [
    0,0,0,0,0,0;
    0.25,0.25,0,0,0,0;
    0.137776,-0.055776,0.25,0,0,0;
    0.14463686602698217,-0.22393190761334475,0.4492950415863626,0.25,0,0;
    0.09825878328356477,-0.5915442428196704,0.8101210538282996,0.283164405707806,0.25,0;
    0.15791629516167136,0,0.18675894052400077,0.6805652953093346,-0.27524053099500667,0.25];
  constant Real iC[6] = {0,0.5,0.332,0.62,0.85,1};
  constant Real iB[6] = {0.15791629516167136,0,0.18675894052400077,0.6805652953093346,-0.27524053099500667,0.25};
  constant Real iD[6] = {0.15471180076321217,0,0.18920519166068023,0.7020453712289219,-0.3191873990635791,0.27322503541076487};
  constant Integer embeddedOrder = 3;

  function step "Advance one accepted ARK436 step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_ARK436L2SA_ERK_6_3_4</code> and
<code>ARKODE_ARK436L2SA_DIRK_6_3_4</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end ARK436;
