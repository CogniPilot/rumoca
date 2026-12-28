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
  end objective;

  function qualityContribution "Squared prediction error and centered target"
    input Real prediction, target, targetTotal;
    input Integer samples(min=1);
    output Real pair[2];
  algorithm
    pair := {(prediction-target)^2,(target-targetTotal/samples)^2};
  end qualityContribution;

  function quality "Mean squared error and fraction of target variance explained"
    input Integer samples(min=1);
    input Real totals[2] "Sum of qualityContribution over the training window";
    output Real metrics[2];
  algorithm
    metrics[1] := totals[1]/samples;
    metrics[2] := 1-metrics[1]/(totals[2]/samples+1e-12);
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
