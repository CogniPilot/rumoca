// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
package ValueFit "Value regression on a window of transitions"
  function lambdaReturn "One backward step, with independent truncation and termination"
    input Real reward;
    input Real bootstrap "Value at the next observation before any reset";
    input Real following "Next return, initialized to the final bootstrap";
    input Boolean terminated;
    input Boolean reset;
    input Real gamma(min=0,max=1);
    input Real lambda(min=0,max=1);
    output Real target;
  protected
    Real continuation;
  algorithm
    continuation := (1-lambda)*bootstrap + lambda*(if reset then bootstrap else following);
    target := if terminated then reward else reward+gamma*continuation;
    annotation(Documentation(info="<html>
<p>Work backwards from the last bootstrap value. A true termination returns just the reward.
For a reset caused by a time limit, use the observation before reset. Reward 2, bootstrap 4
and discount 0.9 then give 5.6 for any lambda.</p>
</html>"));
  end lambdaReturn;

  function objective "Loss contribution and pullback of the mean value loss"
    input Integer batch(min=1);
    input Real prediction;
    input Real target;
    output Real pair[2];
  protected
    Real residual;
  algorithm
    residual := prediction-target;
    pair := {residual^2/batch, 2*residual/batch};
    annotation(Documentation(info="<html>
<p>The first entry contributes to the batch mean squared error and the second is its
derivative with respect to this prediction. With four samples, prediction 3 and target 1, the
pair is <code>{1,1}</code>.</p>
</html>"));
  end objective;

  function qualityContribution "Squared prediction error and centered target"
    input Real prediction, target, targetTotal;
    input Integer samples(min=1);
    output Real pair[2];
  algorithm
    pair := {(prediction-target)^2,(target-targetTotal/samples)^2};
    annotation(Documentation(info="<html>
<p>Pass the sum of targets across the full window and its sample count. Accumulate both
outputs across samples to compare squared prediction error with variation about the mean
target.</p>
</html>"));
  end qualityContribution;

  function quality "Mean squared error and fraction of target variance explained"
    input Integer samples(min=1);
    input Real totals[2] "Sum of qualityContribution over the training window";
    output Real metrics[2];
  algorithm
    metrics[1] := totals[1]/samples;
    metrics[2] := 1-metrics[1]/(totals[2]/samples+1e-12);
    annotation(Documentation(info="<html>
<p>The first metric is mean squared error. The second falls below zero if the error exceeds
the target variance plus the small denominator offset. Interpret that fraction cautiously for
nearly constant targets.</p>
</html>"));
  end quality;

  function updateStatistics "Blend population statistics after a window"
    input Real mean;
    input Real variance(min=0);
    input Real total;
    input Real sumSquares(min=0);
    input Integer samples(min=1);
    input Real rate(min=0,max=1);
    input Real varianceFloor(min=0);
    output Real updated[2];
  protected
    Real batchMean, batchVariance;
  algorithm
    batchMean := total/samples;
    batchVariance := max(sumSquares/samples-batchMean^2,varianceFloor);
    updated := {(1-rate)*mean+rate*batchMean,(1-rate)*variance+rate*batchVariance};
    annotation(Documentation(info="<html>
<p>Supply the sum and sum of squares over the same window. The variance floor applies to the
incoming population variance before blending. A rate of zero preserves the previous statistics
and a rate of one replaces them.</p>
</html>"));
  end updateStatistics;

  annotation(Documentation(info="<html>
<p>Use the statistics at the start of the rollout for all its predictions
and minibatches. Compute the TD(&lambda;) targets backwards in each
environment, stopping at resets. A time limit still bootstraps the
transition that reached it. At a task termination the return is the
immediate reward. Train on the pre-transition observations with the
targets held fixed. Update the running statistics for the next window.</p>
<p>See R. S. Sutton, <a href=\"https://doi.org/10.1007/BF00115009\">Learning
to predict by the methods of temporal differences</a> (1988).</p>
</html>"));
end ValueFit;
