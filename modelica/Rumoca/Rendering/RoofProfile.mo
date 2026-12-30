within Rumoca.Rendering;
package RoofProfile "Inference and training of procedural roof sections"
  model Mapped "Use measured dimensions before priors in image-free parcels"
    input Real ridge,edge,measured,levels,rise;
    output Real top,eaves;
  protected
    Real pitch,estimate;
  equation
    pitch = noEvent(if rise>=0 then rise else if levels>=4 then 0 else min(3.4,max(0,ridge-edge)));
    estimate = noEvent(if levels>0 then 3.15*levels+pitch else ridge);
    top = noEvent(if measured>0 then measured else max(2.1,estimate));
    eaves = top-min(0.48*top,pitch);
  end Mapped;
  function evaluate "Fit ridge and edge heights and propagate the loss through the section"
    input Real x[16] "Intercept, standardized footprint and optical features";
    input Real baseline[2,4] "Footprint regression for log height and edge slope";
    input Real encoder[8,16], decoder[2,8] "Residual network weights";
    input Real target[2] "Reference log heights in metres at ridge and outer roof";
    output Real result[147] "Two heights (m), loss and row-major encoder and decoder derivatives";
  protected
    Real hidden[8], raw[2], surfaceLog[2], residual[2], norm[2], delta[2], adjoint[8];
    Real slope, rowGradient[2];
  algorithm
    hidden := tanh(encoder*x);
    raw := baseline*x[1:4] + decoder*hidden;
    slope := tanh(raw[2]);
    surfaceLog := {raw[1], raw[1] - 0.35*(1 + slope)};
    for i in 1:2 loop
      result[i] := exp(surfaceLog[i]);
      residual[i] := surfaceLog[i] - target[i];
      norm[i] := sqrt(0.04 + residual[i]^2);
      delta[i] := residual[i]/norm[i];
    end for;
    result[3] := norm[1] + norm[2] - 0.4;
    rowGradient := {delta[1] + delta[2], -0.35*(1 - slope^2)*delta[2]};
    for i in 1:8 loop
      adjoint[i] := (1-hidden[i]^2)*(decoder[1,i]*rowGradient[1] + decoder[2,i]*rowGradient[2]);
      for j in 1:16 loop
        result[3 + (i-1)*16 + j] := adjoint[i]*x[j];
      end for;
      for k in 1:2 loop
        result[131 + (k-1)*8 + i] := rowGradient[k]*hidden[i];
      end for;
    end for;
  end evaluate;
  function channel "Scalar projection for a compiled sample"
    input Real x[16], baseline[2,4], encoder[8,16], decoder[2,8], target[2];
    input Integer index;
    output Real value;
  protected
    Real values[147];
  algorithm
    values := evaluate(x,baseline,encoder,decoder,target);
    value := values[index];
  end channel;

  model Predict "Optical inference uses the same two height channels as the training objective"
    input Real x[16], baseline[2,4], encoder[8,16], decoder[2,8];
    output Real result[2];
  equation
    result[1] = channel(x,baseline,encoder,decoder,{0.0,0.0},1);
    result[2] = channel(x,baseline,encoder,decoder,{0.0,0.0},2);
  end Predict;

  model Sample "Stateless orthographic roof-height training sample"
    input Real x[16], baseline[2,4], encoder[8,16], decoder[2,8], target[2];
    output Real result[147];
  algorithm
    for i in 1:147 loop
      result[i] := channel(x,baseline,encoder,decoder,target,i);
    end for;
  end Sample;

  annotation(Documentation(info="<html>
<p>Offline inverse procedural modeling for building scenery. The first four
inputs are a constant, log area, log aspect ratio and rectangular fill.
The remaining channels measure the roof and its immediate surroundings.
All statistics are computed on the training region.</p>
<p>The two samples describe a smooth approximation to the vertical profile.
For training, compare them to log surface heights above local bare earth.
The bounded ridge-to-edge drop keeps the section ordered. The analytic
adjoint holds the footprint and visibility fixed. The discrete choice of
mesh and material follows inference and has no gradient.</p>
<p>See <a href=\"https://doi.org/10.1145/3423422\">Zhang et al.,
Automatic Deep Inference of Procedural Cities from Global-Scale Spatial Data</a>
for the idea of inferring procedural parameters. This estimator uses
individual footprints and aerial laser measurements.</p>
</html>"));
end RoofProfile;
