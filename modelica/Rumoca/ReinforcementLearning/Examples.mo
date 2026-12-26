// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package Examples "Small environments for learning the policy training interface"
  import FO = Rumoca.ReinforcementLearning.FirstOrderPolicyOptimization;

  function resetPoint
    extends Reset;
  algorithm
    state := {0,0};
    observation := {state[1]};
  end resetPoint;

  function stepPoint
    extends Step;
  algorithm
    nextState := {state[1]+0.2*action[1],state[2]+1};
    observation := {nextState[1]};
    reward := -(1-nextState[1])^2;
    terminal := nextState[2] >= 3;
    succeeded := true;
  end stepPoint;

  function reversePoint "Include both routes from position to the next decision"
    extends FO.StepPullback;
  protected
    Real positionSeed;
  algorithm
    positionSeed := nextStateSeed[1]+observationSeed[1]+2*rewardSeed*(1-state[1]-0.2*action[1]);
    stateGradient := {positionSeed,nextStateSeed[2]};
    actionGradient := {0.2*positionSeed};
  end reversePoint;

  model FirstOrderPoint "Train an affine policy through point dynamics"
    parameter Integer regressionSteps(min=0) = 0 annotation(Evaluate=true);
    output Real weights[2];
    output Real objective[4];
    output Real gradient[2];
  equation
    (weights,objective,gradient) = FO.train(function resetPoint(),function stepPoint(),
      function reversePoint(),function FO.affine(),function FO.affinePullback(),
      {0.1,0.2},2,1,{0.2},2,6,4,0.05,discount=0.95,regressionSteps=regressionSteps);
    annotation(Documentation(info="<html>
<p>Simulate to time zero. Each world completes two episodes per update.
Compare the first and final objective. Set regressionSteps to 2 to fit fixed
action targets twice per batch. The policy sees position but cannot see the clock.</p>
</html>"));
  end FirstOrderPoint;

  model PointControl "Train a policy to move a point toward position one"
    extends PPO.Trainer(
      redeclare function reset = resetPoint,
      redeclare function step = stepPoint,
      stateCount=2, observationCount=1, actionCount=1, hiddenCount=3,
      worlds=2, rolloutSteps=4, updates=2, epochs=2);
    annotation(Documentation(info="<html>
<p>The state contains position and elapsed control steps. The policy observes
the position and proposes a displacement scaled by 0.2. The reward is the
negative squared distance to position one. Each episode ends after three
steps, so a four-step rollout includes an episode reset.</p>
<h4>Running the example</h4>
<p>Simulate to time zero. The model collects 16 transitions and reports its
weights and per-update training metrics. You can change the number of
rollouts without changing either environment function.</p>
</html>"));
  end PointControl;
end Examples;
