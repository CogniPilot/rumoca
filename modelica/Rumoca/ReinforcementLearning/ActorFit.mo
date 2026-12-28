// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
package ActorFit "Mirrored action regression for a deterministic policy"
  function activationInput "Linear response and the nonpositive input of the ELU"
    input Real terms[2] "Matrix product and bias";
    output Real values[2];
  algorithm
    values[1] := terms[1]+terms[2];
    values[2] := min(values[1],0.0);
  end activationInput;

  function exponentialMinusOne "The binary32 policy target evaluates this expression with expm1"
    input Real x;
    output Real y;
  algorithm
    y := exp(x)-1;
  end exponentialMinusOne;

  function activationOutput "Evaluate both branches with the same rounded activation"
    input Real pre;
    input Real negative "Exponential minus one at min(pre,0)";
    input Integer kind "0 for identity, 1 for ELU, 2 for tanh";
    output Real pair[2];
  protected
    Real v;
  algorithm
    if kind == 2 then
      v := tanh(pre);
      pair := {v,(1-v)*(1+v)};
    elseif kind == 1 and pre < 0 then
      pair := {negative,negative+1};
    else
      pair := {pre,1};
    end if;
  end activationOutput;

  function activate "Value and local slope for a hidden channel or a code"
    input Real product;
    input Real bias;
    input Integer kind "0 for identity, 1 for ELU, 2 for tanh";
    output Real pair[2];
  protected
    Real affine[2];
  algorithm
    affine := activationInput({product,bias});
    pair := activationOutput(affine[1],exponentialMinusOne(affine[2]),kind);
  end activate;

  function weights "Normalize each masked loss independently across rows and actions"
    input Real live;
    input Real paired;
    input Real totals[2] "Sum of live, sum of live times paired";
    input Integer actions;
    input Real consistency;
    output Real factors[2];
  algorithm
    factors := {live/(max(1.0,totals[1])*actions),
      consistency*(live*paired)/(max(1.0,totals[2])*actions)};
  end weights;

  function objective "Loss and its two derivatives in the original action frame"
    input Real prediction;
    input Real target;
    input Real reflected "Prediction for the mirrored input, mapped back";
    input Real scale "Change of physical command per unit action";
    input Real factors[2];
    output Real lossAndGradient[3];
  protected
    Real a;
    Real d;
    Real g;
  algorithm
    a := (prediction-target)*scale;
    d := (prediction-reflected)*scale;
    g := 2*factors[2]*d*scale;
    lossAndGradient := {factors[1]*a^2 + factors[2]*d^2,2*factors[1]*a*scale+g,-g};
  end objective;

  function clip "Apply the global norm limit before clipping individual components"
    input Real gradient;
    input Real sumSquares;
    input Real normLimit;
    input Real elementLimit;
    output Real clipped;
  algorithm
    clipped := if normLimit > 0 and sumSquares > normLimit^2 then
      (gradient/sqrt(sumSquares))*normLimit else gradient;
    if elementLimit > 0 then
      clipped := max(-elementLimit,min(elementLimit,clipped));
    end if;
  end clip;

  annotation(Documentation(info="<html><p>Use with ActionTargets for first-order
policy optimization. A batch contains a regression mask and a separate
symmetry mask. Reflect observations and map the resulting actions back
before calling objective. Its third output component propagates through the
transpose of that reflection. Both predictions contribute to the update.
See <a href=\"https://arxiv.org/abs/2611.39503\">Lu et al. (2026)</a>
and <a href=\"https://github.com/sailab-ai/NablaPO\">NablaPO</a>.</p></html>"));
end ActorFit;
