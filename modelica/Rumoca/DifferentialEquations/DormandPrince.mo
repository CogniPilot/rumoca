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
    import M = Rumoca.DifferentialEquations.EmbeddedMethods;
    input Real t;
    input Real h;
    output Real times[6];
  algorithm
    times := {t+h*M.dpC[2],t+h*M.dpC[3],t+h*M.dpC[4],t+h*M.dpC[5],t+h,t+h};
  end stageTimes;

  function stagePoint "Compute one trial state using only already evaluated columns of k"
    import M = Rumoca.DifferentialEquations.EmbeddedMethods;
    input Real x[:];
    input Real h;
    input Real k[size(x,1),7];
    input Integer stage(min=2,max=7);
    output Real point[size(x,1)];
  algorithm
    point := fill(0.0,size(x,1));
    for i in 1:size(x,1) loop
      if stage == 2 then
        point[i] := x[i] + h*(M.dpA[2,1]*k[i,1]);
      elseif stage == 3 then
        point[i] := x[i] + h*(M.dpA[3,1]*k[i,1] + M.dpA[3,2]*k[i,2]);
      elseif stage == 4 then
        point[i] := x[i] + h*(M.dpA[4,1]*k[i,1] + M.dpA[4,2]*k[i,2] + M.dpA[4,3]*k[i,3]);
      elseif stage == 5 then
        point[i] := x[i] + h*(M.dpA[5,1]*k[i,1] + M.dpA[5,2]*k[i,2]
            + M.dpA[5,3]*k[i,3] + M.dpA[5,4]*k[i,4]);
      elseif stage == 6 then
        point[i] := x[i] + h*(M.dpA[6,1]*k[i,1] + M.dpA[6,2]*k[i,2] + M.dpA[6,3]*k[i,3]
            + M.dpA[6,4]*k[i,4] + M.dpA[6,5]*k[i,5]);
      else
        point[i] := DenseOutput.endpoint(x[i],h,
            DenseOutput.dormandPrinceSlope(k[i,1],k[i,3],k[i,4],k[i,5],k[i,6]));
      end if;
    end for;
  end stagePoint;

  function estimate "Measure the difference of the two rounded endpoints and the initial jump"
    import M = Rumoca.DifferentialEquations.EmbeddedMethods;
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
      low := x[i] + h*(M.dpLow[1]*k[i,1] + M.dpLow[3]*k[i,3] + M.dpLow[4]*k[i,4]
          + M.dpLow[5]*k[i,5] + M.dpLow[6]*k[i,6] + M.dpLow[7]*k[i,7]);
      scale := M.errorScale(x[i],high[i],atol[i],rtol);
      error := M.errorRatio(high[i],low,scale);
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
    accepted := EmbeddedMethods.accepted(embedded) and EmbeddedMethods.accepted(jump);
    factor := embeddedStepFactor(embedded,EmbeddedMethods.dpOrder);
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
      f,t,x,h,atol,rtol,maxTrials,startDerivative,reuseStartDerivative,function trial(),EmbeddedMethods.dpOrder);
    annotation(Inline=true);
  end step;

  annotation (Documentation(info="<html>
<p>Use <a href='modelica://Rumoca.DifferentialEquations.DormandPrince.step'>step</a>
with the <a href='modelica://Rumoca.DifferentialEquations.AcceptedStep'>accepted-step interface</a>.</p>
</html>"));
end DormandPrince;
