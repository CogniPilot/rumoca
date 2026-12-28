// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
package PolicyWindow "Continuous policy inputs and local pullbacks during a rollout"
  function bounded "Clipped value and slope, with the symmetric subgradient at the boundary"
    input Real signal;
    input Real limit(min=0);
    output Real pair[2];
  algorithm
    pair[1] := min(max(signal,-limit),limit);
    pair[2] := if abs(signal) < limit then 1.0 else if abs(signal) == limit then 0.5 else 0.0;
  end bounded;

  function normalize "One channel of a frozen running observation normalizer"
    input Real signal;
    input Real mean;
    input Real variance(min=0);
    input Real epsilon(min=0);
    input Real limit(min=0);
    output Real pair[2] "Feature and derivative with respect to the observation";
  protected
    Real deviation;
  algorithm
    deviation := sqrt(variance+epsilon);
    pair := bounded((signal-mean)/deviation,limit);
    pair[2] := pair[2]/deviation;
  end normalize;

  function explore "Reparameterized independent Gaussian exploration"
    input Real nominal;
    input Real deviation(min=0);
    input Real draw "Standard normal variate";
    output Real action;
  algorithm
    action := nominal+deviation*draw;
  end explore;

  function pull "Accumulate the contribution of one input channel along a shared history"
    input Real linearization[2] "Incoming cotangent and local derivative";
    input Real previous;
    output Real total;
  algorithm
    total := previous+linearization[1]*linearization[2];
  end pull;


  function average "Exponential moving average of one parameter after an optimizer update"
    input Real previous;
    input Real current;
    input Real decay(min=0,max=1);
    output Real averaged;
  algorithm
    averaged := decay*previous+(1-decay)*current;
  end average;

  annotation(Documentation(info="<html>
<p>The actor consumes a finite history of sensor frames. A frame can influence
many later actions, so each reverse step adds a contribution to the history
before shifting to the preceding frame. At an independent reset, discard the
future history cotangent. The value estimator can still contribute a seed at
a time limit through the final observation before the reset.</p>
<p>During a rollout the running statistics and network parameters stay fixed.
The second channel of each pair is the derivative of the first with respect
to the input signal. A zero exploration deviation evaluates the nominal
policy.</p>
</html>"));
end PolicyWindow;
