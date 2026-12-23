// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations.SundialsARK;
package ARK437 "Order-4 additive Runge–Kutta method with an order-3 embedding"
  constant Real eA[7,7] = [
    0,0,0,0,0,0,0;
    0.247,0,0,0,0,0,0;
    0.06175,0.35990537495307723,0,0,0,0,0;
    0.05301658458687121,0.3594926452932843,-0.07750922988015546,0,0,0,0;
    0.0584171594478,-0.16313824817772324,-0.1973209097979841,0.3770419985279074,0,0,0;
    0.538530322708108,-0.4549774689591667,1.256290562342994,-0.47828452721130055,-0.16155888888063494,0,0;
    0.23221715782277083,0.23221715782277083,-6.809994375038098,7.3618585524244216,-1.374879077940698,1.3585805849088326,0];
  constant Real eC[7] = {0,0.247,0.42165537495307726,0.335,0.075,0.7,1};
  constant Real eB[7] = {0,0,0.5161107283174237,-0.1460635639385708,0.23473048589019332,0.27172234973095377,0.1235};
  constant Real eD[7] = {0,0,0.5175217461593482,-0.15173820706113939,0.23672007870234135,0.2754463821994498,0.12205};
  constant Real iA[7,7] = [
    0,0,0,0,0,0,0;
    0.1235,0.1235,0,0,0,0,0;
    0.14907768747653863,0.14907768747653863,0.1235,0,0,0,0;
    0.12483442871739439,0.12483442871739439,-0.03816885743478878,0.1235,0,0,0;
    -0.07303194030218091,-0.07303194030218091,-0.2434356871601467,0.3409995677645085,0.1235,0,0;
    -0.15296500088128806,-0.15296500088128806,0.07220562047433587,0.40430630248551713,0.4059180788027232,0.1235,0;
    0,0,0.5161107283174237,-0.1460635639385708,0.23473048589019332,0.27172234973095377,0.1235];
  constant Real iC[7] = {0,0.247,0.42165537495307726,0.335,0.075,0.7,1};
  constant Real iB[7] = {0,0,0.5161107283174237,-0.1460635639385708,0.23473048589019332,0.27172234973095377,0.1235};
  constant Real iD[7] = {0,0,0.5175217461593482,-0.15173820706113939,0.23672007870234135,0.2754463821994498,0.12205};
  constant Integer embeddedOrder = 3;

  function step "Advance one accepted ARK437 step"
    extends AdditiveRungeKutta.SplitStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) :=
      AdditiveRungeKutta.step(f,t,x,h,atol,rtol,maxTrials,startDerivative,
        reuseStartDerivative,implicitRhs,linearize,maxNewtonIterations,
        eA,iA,eC,iC,eB,iB,eB-eD,iB-iD,embeddedOrder+1);
  end step;

  annotation (Documentation(info="<html>
<p>The SUNDIALS 7.9.0 pair <code>ARKODE_ARK437L2SA_ERK_7_3_4</code> and
<code>ARKODE_ARK437L2SA_DIRK_7_3_4</code>. Decimal literals preserve the upstream Float64
table entries. The <code>eD</code> and <code>iD</code> vectors hold the
embedded weights.</p>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS Butcher tables</a></p>
</html>"));
end ARK437;
