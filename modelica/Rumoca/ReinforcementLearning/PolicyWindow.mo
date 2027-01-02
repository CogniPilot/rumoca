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
    annotation(Documentation(info="<html>
<p>The first entry clips the signal to ±limit. The second is the chosen derivative, one
inside, zero outside and 0.5 exactly at either boundary. For example,
<code>bounded(2,2)</code> gives <code>{2,0.5}</code>.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Keep the mean and variance fixed over the rollout. Require a positive sum of variance and
epsilon. The second result includes the inverse standard deviation and the slope of the
clipping operation.</p>
</html>"));
  end normalize;

  function explore "Reparameterized independent Gaussian exploration"
    input Real nominal;
    input Real deviation(min=0);
    input Real draw "Standard normal variate";
    output Real action;
  algorithm
    action := nominal+deviation*draw;
    annotation(Documentation(info="<html>
<p>Supply a standard normal draw. The action is the nominal value plus the draw times the
standard deviation. Reuse the draw to compare two policies under the same perturbation.</p>
</html>"));
  end explore;

  function pull "Accumulate the contribution of one input channel along a shared history"
    input Real linearization[2] "Incoming cotangent and local derivative";
    input Real previous;
    output Real total;
  algorithm
    total := previous+linearization[1]*linearization[2];
    annotation(Documentation(info="<html>
<p>Multiply the incoming loss derivative by the local slope and add it to the previous total.
Accumulate once for each use of a shared observation in the history window.</p>
</html>"));
  end pull;


  function average "Exponential moving average of one parameter after an optimizer update"
    input Real previous;
    input Real current;
    input Real decay(min=0,max=1);
    output Real averaged;
  algorithm
    averaged := decay*previous+(1-decay)*current;
    annotation(Documentation(info="<html>
<p>The decay weights the old parameter. With previous value 2, current value 6 and decay 0.75,
the moving average is 3.</p>
</html>"));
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
