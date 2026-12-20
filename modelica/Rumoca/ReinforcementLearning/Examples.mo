// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package Examples "Small environments for learning the policy training interface"
  model PointControl "Train a policy to move a point toward position one"
    extends PPO.Trainer(
      redeclare function reset = resetPoint,
      redeclare function step = stepPoint,
      stateCount=2, observationCount=1, actionCount=1, hiddenCount=3,
      worlds=2, rolloutSteps=4, updates=2, epochs=2);
  protected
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
