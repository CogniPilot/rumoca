// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package Tsitouras "Adaptive Tsitouras 5(4) integration"
  constant Real a[7,7] = [
    0,0,0,0,0,0,0;
    0.161,0,0,0,0,0,0;
    -0.008480655492356989,0.335480655492357,0,0,0,0,0;
    2.8971530571054935,-6.359448489975075,4.3622954328695815,0,0,0,0;
    5.325864828439257,-11.748883564062828,7.4955393428898365,-0.09249506636175525,0,0,0;
    5.86145544294642,-12.92096931784711,8.159367898576159,-0.071584973281401,-0.028269050394068383,0,0;
    0.09646076681806523,0.01,0.4798896504144996,1.379008574103742,-3.290069515436081,2.324710524099774,0];
  constant Real c[7] = {0,0.161,0.327,0.9,0.9800255409045097,1,1};
  constant Real d[7] = {0.001780011052225777,0.0008164344596567469,-0.007880878010261995,
    0.1447110071732629,-0.5823571654525552,0.45808210592918697,-1/66};
  constant Real quartic[7] = {-1.0530884977290216,0.1017,2.490627285651253,
    -16.548102889244902,47.37952196281928,-34.87065786149661,2.5};

  function trial "One Tsitouras trial and its fourth-order continuous extension"
    extends EmbeddedTrial;
  protected
    Real k[7,size(x,1)];
    Real slope[size(x,1)];
  algorithm
    k := zeros(7,size(x,1));
    k[1,:] := if useFirstDerivative then firstDerivative else f(t,x);
    for i in 2:6 loop
      k[i,:] := f(t + h*c[i], x + h*(a[i,:]*k));
    end for;
    slope := a[7,:]*k;
    xNext := x + h*slope;
    endDerivative := f(t+h,xNext);
    k[7,:] := endDerivative;
    error := h*(d*k);
    dense[:,1] := slope;
    dense[:,2] := k[1,:] - slope;
    dense[:,3] := slope - endDerivative - dense[:,2];
    dense[:,4] := quartic*k;
  end trial;

  function step "Advance by one accepted Tsitouras 5(4) step"
    extends AcceptedStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) := adaptiveEmbeddedStep(
      f,t,x,h,atol,rtol,maxTrials,startDerivative,reuseStartDerivative,function trial(),5);
  end step;

  annotation(Documentation(info="<html><p>Tsitouras (2011),
    <a href='https://doi.org/10.1016/j.camwa.2011.06.002'>Runge–Kutta pairs of order 5(4)</a>.</p></html>"));
end Tsitouras;
