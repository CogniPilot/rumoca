// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package DormandPrince "Adaptive Dormand–Prince 5(4) integration"
  function limits "Resolution, hidden-departure retry budget and order of the continuous extension"
    output Real minimum;
    output Integer retakes;
    output Integer denseOrder;
  algorithm
    minimum := 1.0e-12;
    retakes := 8;
    denseOrder := 4;
  end limits;

  function stageTimes "Abscissae for the stages following the initial derivative"
    input Real t;
    input Real h;
    output Real times[6];
  algorithm
    times := {t+h*(1/5), t+h*(3/10), t+h*(4/5), t+h*(8/9), t+h, t+h};
  end stageTimes;

  function stagePoint "Compute one trial state using only already evaluated columns of k"
    input Real x[:];
    input Real h;
    input Real k[size(x,1),7];
    input Integer stage(min=2,max=7);
    output Real point[size(x,1)];
  algorithm
    point := fill(0.0,size(x,1));
    for i in 1:size(x,1) loop
      if stage == 2 then
        point[i] := x[i] + h*((1/5)*k[i,1]);
      elseif stage == 3 then
        point[i] := x[i] + h*((3/40)*k[i,1] + (9/40)*k[i,2]);
      elseif stage == 4 then
        point[i] := x[i] + h*((44/45)*k[i,1] - (56/15)*k[i,2] + (32/9)*k[i,3]);
      elseif stage == 5 then
        point[i] := x[i] + h*((19372/6561)*k[i,1] - (25360/2187)*k[i,2]
            + (64448/6561)*k[i,3] - (212/729)*k[i,4]);
      elseif stage == 6 then
        point[i] := x[i] + h*((9017/3168)*k[i,1] - (355/33)*k[i,2] + (46732/5247)*k[i,3]
            + (49/176)*k[i,4] - (5103/18656)*k[i,5]);
      else
        point[i] := DenseOutput.endpoint(x[i],h,
            DenseOutput.dormandPrinceSlope(k[i,1],k[i,3],k[i,4],k[i,5],k[i,6]));
      end if;
    end for;
  end stagePoint;

  function estimate "Measure the difference of the two rounded endpoints and the initial jump"
    import T = Rumoca.LinearAlgebra.Transformations;
    input Real x[:];
    input Real high[size(x,1)];
    input Real h;
    input Real k[size(x,1),7];
    input Real atol[size(x,1)];
    input Real rtol;
    input Boolean fresh;
    output Real embedded;
    output Real jump;
    output Boolean finite;
  protected
    Real low;
    Real scale;
    Real error;
    Real defect;
  algorithm
    embedded := 0;
    jump := 0;
    finite := true;
    for i in 1:size(x,1) loop
      low := x[i] + h*((5179/57600)*k[i,1] + (7571/16695)*k[i,3] + (393/640)*k[i,4]
          - (92097/339200)*k[i,5] + (187/2100)*k[i,6] + (1/40)*k[i,7]);
      scale := max(atol[i]+rtol*max(abs(x[i]),abs(high[i])),2.2250738585072014e-308);
      error := abs(high[i]-low)/scale;
      defect := if fresh then DenseOutput.dormandPrinceStartDefect(
          h,k[i,1],k[i,2],k[i,3],k[i,4],k[i,7])/scale else 0;
      finite := finite and T.finite(error) and T.finite(defect);
      embedded := max(embedded,error);
      jump := max(jump,defect);
    end for;
  end estimate;

  function adapt "Choose a retry or the step following an accepted endpoint"
    input Real h;
    input Real embedded;
    input Real jump;
    input Real minimum;
    output Real suggestion;
    output Boolean accepted;
  protected
    Real factor;
  algorithm
    accepted := embedded <= 1 and jump <= 1;
    factor := embeddedStepFactor(embedded,5);
    // The isolated initial jump contributes linearly and only limits retries.
    if jump > 1 then
      factor := min(factor,embeddedStepFactor(jump,1));
    end if;
    suggestion := max(minimum,h*factor);
  end adapt;

  function propose "Clip to the requested end, allowing a final short interval"
    input Real t;
    input Real stop;
    input Real suggestion;
    input Real minimum;
    output Real h;
    output Boolean advances;
  protected
    Real remaining = stop-t;
  algorithm
    h := min(suggestion,remaining);
    advances := h > 0 and t+h > t and (h >= minimum or h >= remaining);
  end propose;

  function discard "Shorten a discarded step without passing the host bound"
    input Real t;
    input Real stop;
    input Real h;
    output Real retry;
  algorithm
    retry := min(h*0.25,stop-t);
  end discard;

  function retake "Land no later than a hidden domain departure"
    input Real t;
    input Real h;
    input Real abscissa;
    input Real minimum;
    output Real retry;
    output Boolean advances;
  algorithm
    retry := max(minimum,h*min(abscissa,0.5));
    advances := retry < h and t+retry > t;
  end retake;

  function trial "Dormand-Prince 5(4) endpoint, embedded error, and Shampine quartic extension"
    extends EmbeddedTrial;
  protected
    Real k[size(x,1),7];
    Real times[6];
    Real point[size(x,1)];
    Real slope;
  algorithm
    times := stageTimes(t,h);
    k := fill(0.0,size(x,1),7);
    k[:,1] := if useFirstDerivative then firstDerivative else f(t,x);
    for stage in 2:7 loop
      point := stagePoint(x,h,k,stage);
      k[:,stage] := f(times[stage-1],point);
    end for;
    xNext := point;
    endDerivative := k[:,7];
    for i in 1:size(x,1) loop
      // The embedded trial returns the direct difference of the slopes.
      error[i] := h*((71/57600)*k[i,1] - (71/16695)*k[i,3] + (71/1920)*k[i,4]
          - (17253/339200)*k[i,5] + (22/525)*k[i,6] - k[i,7]/40);
      slope := DenseOutput.dormandPrinceSlope(k[i,1],k[i,3],k[i,4],k[i,5],k[i,6]);
      dense[i,:] := DenseOutput.shampine(slope,k[i,1],k[i,3],k[i,4],k[i,5],k[i,6],k[i,7]);
    end for;
    annotation(Inline=true, Documentation(info="<html><p>Dormand and Prince (1980),
    <a href=\"https://doi.org/10.1016/0771-050X(80)90013-3\">A family of embedded Runge-Kutta formulae</a>.
    Dense output uses Shampine (1986),
    <a href=\"https://doi.org/10.1090/S0025-5718-1986-0815836-3\">Some practical Runge-Kutta formulas</a>.</p></html>"));
  end trial;

  function step "Advance by one accepted Dormand-Prince 5(4) step"
    extends AcceptedStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) := adaptiveEmbeddedStep(
      f,t,x,h,atol,rtol,maxTrials,startDerivative,reuseStartDerivative,function trial(),5);
    annotation(Inline=true);
  end step;

  annotation (Documentation(info="<html>
<p>Use <a href='modelica://Rumoca.DifferentialEquations.DormandPrince.step'>step</a>
with the <a href='modelica://Rumoca.DifferentialEquations.AcceptedStep'>accepted-step interface</a>.</p>
</html>"));
end DormandPrince;
