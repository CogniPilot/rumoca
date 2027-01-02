// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package Examples "Small environments for learning the policy training interface"
  import FO = Rumoca.ReinforcementLearning.FirstOrderPolicyOptimization;

  function resetPoint "Start the point at the origin with a zero step count"
    extends Reset;
  algorithm
    state := {0,0};
    observation := {state[1]};
    annotation(Documentation(info="<html>
<p>Use two state entries and one observation. Reset sets position and elapsed steps to zero
and exposes only position. The same initial state is used for every episode.</p>
</html>"));
  end resetPoint;

  function stepPoint "Advance the point and score its squared distance from one"
    extends Step;
  algorithm
    nextState := {state[1]+0.2*action[1],state[2]+1};
    observation := {nextState[1]};
    reward := -(1-nextState[1])^2;
    terminal := nextState[2] >= 3;
    succeeded := true;
    annotation(Documentation(info="<html>
<p>Each call adds 0.2 times the scalar action to position. The reward is minus the squared
distance from the new position to 1. From reset, action 1 gives observation 0.2 and reward
−0.64. The third step ends the episode.</p>
</html>"));
  end stepPoint;

  function reversePoint "Include both routes from position to the next decision"
    extends FO.StepPullback;
  protected
    Real positionSeed;
  algorithm
    positionSeed := nextStateSeed[1]+observationSeed[1]+2*rewardSeed*(1-state[1]-0.2*action[1]);
    stateGradient := {positionSeed,nextStateSeed[2]};
    actionGradient := {0.2*positionSeed};
    annotation(Documentation(info="<html>
<p>Accumulate derivatives through both the reported position and the next state. With only a
unit reward seed, zero initial position and action 1, the position derivative is 1.6 and the
action derivative is 0.32. The clock passes its state seed through unchanged.</p>
</html>"));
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
  annotation(Documentation(info="<html>
<p>The point has two state entries, position and elapsed steps. Only position is observable.
Compare
<a href=\"modelica://Rumoca.ReinforcementLearning.Examples.PointControl\">PointControl</a>
with
<a href=\"modelica://Rumoca.ReinforcementLearning.Examples.FirstOrderPoint\">FirstOrderPoint</a>
to see which extra derivative information a differentiable environment must supply.</p>
</html>"));
end Examples;
