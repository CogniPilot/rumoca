// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.ReinforcementLearning;
package FirstOrderPolicyOptimization "Pathwise gradients through a finite simulation window"
  partial function Actor "Evaluate a deterministic policy"
    input Real weights[:];
    input Real observation[:];
    input Integer actionCount;
    output Real action[actionCount];
    annotation(Documentation(info="<html>
<p>Map one observation vector and a flat parameter vector to exactly <code>actionCount</code>
values. Keep the output order consistent with the action scales.
<a href=\"modelica://Rumoca.ReinforcementLearning.FirstOrderPolicyOptimization.affine\">affine</a>
is a minimal implementation.</p>
</html>"));
  end Actor;

  partial function ActorPullback "Transpose derivative of Actor applied to actionSeed"
    input Real weights[:];
    input Real observation[:];
    input Real actionSeed[:];
    output Real weightGradient[size(weights,1)];
    output Real observationGradient[size(observation,1)];
    annotation(Documentation(info="<html>
<p>Supply one sensitivity per action. The two results have the lengths of the weights and
observations. The observation contribution carries a later decision’s effect back through an
earlier environment step.</p>
</html>"));
  end ActorPullback;

  partial function StepPullback "Transpose derivative of Step on the recorded transition"
    input Real state[:];
    input Real action[:];
    input Real nextStateSeed[size(state,1)];
    input Real observationSeed[:] "Seed on the observation returned by Step";
    input Real rewardSeed;
    output Real stateGradient[size(state,1)];
    output Real actionGradient[size(action,1)];
    annotation(Documentation(info="<html>
<p>Differentiate the scalar product of each real output of Step with its seed.
Include action scaling, observation processing and the reward, including its
dependence on the new state. Replay the same random draws and discrete branch.
A terminal step still earns its reward. Reset is independent of the policy.</p>
</html>"));
  end StepPullback;

  function affine "One bias after each row of observation weights"
    extends Actor;
  protected
    Integer stride = size(observation,1)+1;
  algorithm
    assert(size(weights,1) == stride*actionCount,"Invalid affine policy size");
    for i in 1:actionCount loop
      action[i] := weights[i*stride];
      for j in 1:size(observation,1) loop
        action[i] := action[i]+weights[(i-1)*stride+j]*observation[j];
      end for;
    end for;
    annotation(Documentation(info="<html>
<p>For n observations and m actions supply m successive groups of n weights and a bias. With
one action, weights {2,1} and observation {3} give {7}. The function checks the total
parameter count.</p>
</html>"));
  end affine;

  function affinePullback "Reverse derivative of the affine policy"
    extends ActorPullback;
  protected
    Integer stride = size(observation,1)+1;
  algorithm
    assert(size(weights,1) == stride*size(actionSeed,1),"Invalid affine policy size");
    observationGradient := zeros(size(observation,1));
    weightGradient := zeros(size(weights,1));
    for i in 1:size(actionSeed,1) loop
      weightGradient[i*stride] := actionSeed[i];
      for j in 1:size(observation,1) loop
        weightGradient[(i-1)*stride+j] := actionSeed[i]*observation[j];
        observationGradient[j] := observationGradient[j]+actionSeed[i]*weights[(i-1)*stride+j];
      end for;
    end for;
    annotation(Documentation(info="<html>
<p>Use the same flat order as
<a href=\"modelica://Rumoca.ReinforcementLearning.FirstOrderPolicyOptimization.affine\">affine</a>.
With weights {2,1}, observation {3} and action seed {1}, the weight gradient is {3,1} and the
observation gradient is {2}.</p>
</html>"));
  end affinePullback;

  function reverseWindow "Differentiate a weighted sum of rewards in one world"
    input StepPullback reverseStep;
    input ActorPullback reverseActor;
    input Real weights[:];
    input Real state[:,:] "State before each decision";
    input Real observation[size(state,1),:] "Policy input before each decision";
    input Real action[size(state,1),:];
    input Boolean terminal[size(state,1)];
    input Real rewardSeed[size(state,1)];
    input Real finalStateSeed[size(state,2)] "Optional bootstrap derivative at the horizon";
    input Real finalObservationSeed[size(observation,2)];
    output Real gradient[size(weights,1)];
    output Real actionGradient[size(state,1),size(action,2)];
  protected
    Real stateSeed[size(state,2)];
    Real actionSeed[size(action,2)];
    Real observationSeed[size(observation,2)];
    Real contribution[size(weights,1)];
  algorithm
    gradient := zeros(size(weights,1));
    stateSeed := finalStateSeed;
    observationSeed := finalObservationSeed;
    for t in size(state,1):-1:1 loop
      if terminal[t] then
        stateSeed := zeros(size(state,2));
        observationSeed := zeros(size(observation,2));
      end if;
      (stateSeed,actionSeed) := reverseStep(
        state[t,:],action[t,:],stateSeed,observationSeed,rewardSeed[t]);
      actionGradient[t,:] := actionSeed;
      (contribution,observationSeed) := reverseActor(weights,observation[t,:],actionSeed);
      gradient := gradient+contribution;
    end for;
    annotation(Documentation(info="<html>
<p>Supply one row per decision in time order. Reverse accumulation clears sensitivities from
later states and observations at terminal rows while retaining the terminal reward. The first
output sums weight derivatives across decisions and the second keeps a row per action
vector.</p>
</html>"));
  end reverseWindow;

  function regressionGradient "Gradient of mean half squared error on fixed action targets"
    input Actor actor;
    input ActorPullback reverseActor;
    input Real weights[:];
    input Real observation[:,:];
    input Real target[size(observation,1),:];
    input Real ascent[size(target,1),size(target,2)];
    input Integer liveCount;
    output Real gradient[size(weights,1)];
  protected
    Real error[size(target,2)];
    Real contribution[size(weights,1)];
    Real unused[size(observation,2)];
  algorithm
    gradient := zeros(size(weights,1));
    for row in 1:size(target,1) loop
      if max(abs(ascent[row,:])) > 0 then
        error := actor(weights,observation[row,:],size(target,2))-target[row,:];
        (contribution,unused) := reverseActor(weights,observation[row,:],error);
        gradient := gradient+contribution;
      end if;
    end for;
    gradient := gradient/max(1,liveCount);
    annotation(Documentation(info="<html>
<p>Pair each observation row with a fixed action target. Rows whose ascent vector is zero are
skipped. Set <code>liveCount</code> to the number of contributing rows to average the
gradient. The denominator has a floor of one.</p>
</html>"));
  end regressionGradient;

  function train "Train on independent worlds using truncated backpropagation through time"
    input Reset reset;
    input Step step;
    input StepPullback reverseStep;
    input Actor actor;
    input ActorPullback reverseActor;
    input Real initialWeights[:];
    input Integer stateCount(min=1);
    input Integer observationCount(min=1);
    input Real actionScale[:] "Physical units per unit of policy output";
    input Integer worlds(min=1);
    input Integer horizon(min=1);
    input Integer updates(min=1);
    input Real rate(min=0);
    input Real discount(min=0,max=1) = 1;
    input Integer seed = 42;
    input Integer regressionSteps(min=0) = 0 "Zero for direct ascent, positive for fixed target regression";
    input Real stepRms(min=0) = 0.1;
    input Real clipFactor(min=0) = 0;
    output Real weights[size(initialWeights,1)];
    output Real objective[updates] "Mean discounted reward per transition before each update";
    output Real gradient[size(initialWeights,1)] "Ascent gradient at the final recorded objective";
  protected
    Integer actions = size(actionScale,1);
    Integer count = worlds*horizon;
    Integer parameters = size(initialWeights,1);
    Integer row;
    Integer firstRow;
    Integer resetSeed;
    Integer live;
    Integer iteration;
    Boolean succeeded;
    Boolean terminal[count];
    Real draw;
    Real state[worlds,stateCount];
    Real currentState[stateCount];
    Real currentObservation[observationCount];
    Real actionGradient[horizon,actions];
    Real observation[worlds,observationCount];
    Real states[horizon,stateCount];
    Real observations[count,observationCount];
    Real action[count,actions];
    Real ascent[count,actions];
    Real target[count,actions];
    Real reward;
    Real factor;
    Real rewardSeed[horizon];
    Real contribution[parameters];
    Real direction[parameters];
    Real first[parameters];
    Real second[parameters];
  algorithm
    assert(min({worlds,horizon,updates,stateCount,observationCount,actions,parameters}) > 0,
      "Positive rollout and policy dimensions required");
    assert(seed >= 1 and seed < 2147483647 and rate >= 0 and discount >= 0 and discount <= 1
      and regressionSteps >= 0,"Invalid first-order training configuration");
    weights := initialWeights;
    first := zeros(parameters);
    second := zeros(parameters);
    iteration := 0;
    resetSeed := seed;
    observations := zeros(count,observationCount);
    action := zeros(count,actions);
    ascent := zeros(count,actions);
    target := zeros(count,actions);
    terminal := fill(false,count);
    objective := zeros(updates);
    for world in 1:worlds loop
      (resetSeed,draw) := Random.uniform(resetSeed);
      (currentState,currentObservation) := reset(stateCount,observationCount,resetSeed);
      state[world,:] := currentState;
      observation[world,:] := currentObservation;
    end for;
    for update in 1:updates loop
      objective[update] := 0;
      gradient := zeros(parameters);
      for world in 1:worlds loop
        firstRow := (world-1)*horizon+1;
        currentState := state[world,:];
        currentObservation := observation[world,:];
        factor := 1;
        for t in 1:horizon loop
          row := firstRow+t-1;
          states[t,:] := currentState;
          observations[row,:] := currentObservation;
          action[row,:] := actor(weights,currentObservation,actions);
          (currentState,currentObservation,reward,terminal[row],succeeded) :=
            step(states[t,:],action[row,:],observationCount);
          assert(succeeded,"Cannot differentiate a failed environment step");
          rewardSeed[t] := factor;
          objective[update] := objective[update]+reward*factor;
          factor := factor*discount;
          if terminal[row] then
            (resetSeed,draw) := Random.uniform(resetSeed);
            (currentState,currentObservation) := reset(stateCount,observationCount,resetSeed);
            factor := 1;
          end if;
        end for;
        state[world,:] := currentState;
        observation[world,:] := currentObservation;
        (contribution,actionGradient) := reverseWindow(reverseStep,reverseActor,
          weights,states,observations[firstRow:firstRow+horizon-1,:],action[firstRow:firstRow+horizon-1,:],
          terminal[firstRow:firstRow+horizon-1],rewardSeed,zeros(stateCount),zeros(observationCount));
        ascent[firstRow:firstRow+horizon-1,:] := actionGradient;
        gradient := gradient+contribution;
      end for;
      gradient := gradient/count;
      objective[update] := objective[update]/count;
      if regressionSteps > 0 then
        (target,live) := ActionTargets.build(action,ascent,actionScale,stepRms,clipFactor);
      else
        live := count;
      end if;
      for pass in 1:max(1,regressionSteps) loop
        if live > 0 then
          direction := -gradient;
          if regressionSteps > 0 then
            direction := regressionGradient(actor,reverseActor,weights,observations,target,ascent,live);
          end if;
          iteration := iteration+1;
          (weights,first,second) := PPO.adam(weights,direction,first,second,iteration,rate);
        end if;
      end for;
    end for;
    annotation(Documentation(info="<html>
<p>Choose the number of independent environments, steps per window and updates. The action
scales convert policy outputs to physical units. The default uses direct ascent with discount
1 and seed 42. Positive <code>regressionSteps</code> selects repeated fitting to fixed
targets. See
<a href=\"modelica://Rumoca.ReinforcementLearning.Examples.FirstOrderPoint\">FirstOrderPoint</a>
for a two-parameter case.</p>
</html>"));
  end train;

  annotation(Documentation(info="<html>
<p>Use <code>train</code> with an environment and policy that expose
transpose derivatives (vector-Jacobian products). See
<a href='modelica://Rumoca.ReinforcementLearning.Examples.FirstOrderPoint'>FirstOrderPoint</a>.
The actor can use any parameter layout if its pullback uses the same layout.</p>
<p>The objective averages reward times discount raised to the number of steps
since the window start or last reset. A terminal reward counts, but the
next episode sends no derivative into it. Each new window continues from the
previous final state with its history detached. The reference trainer uses
zero bootstrap. External learners can seed <code>reverseWindow</code> with
the derivatives of their terminal value. Discrete decisions are held fixed.
Check derivatives away from impact and termination boundaries.</p>
<p>By default Adam maximizes the return directly. With positive
<code>regressionSteps</code> it fits fixed targets from the recorded
action gradients, using full batches of live rows. This finite-window learner
does not require a critic, replay memory or a specific contact solver.</p>
<h4>References</h4>
<ul>
<li>Heess et al. (2015), <a href='https://arxiv.org/abs/1510.09142'>Learning Continuous Control Policies by Stochastic Value Gradients</a>.</li>
<li>Zamora Mora et al. (2021), <a href='https://proceedings.mlr.press/v139/mora21a.html'>PODS: Policy Optimization via Differentiable Simulation</a>.</li>
<li>Lu et al. (2026), <a href='https://arxiv.org/abs/2610.41654'>∇Mimic: Ultra-Efficient Humanoid Control with Differentiable Simulation</a> and
<a href='https://arxiv.org/abs/2611.39503'>∇PO: Ultra-Efficient Policy Optimization Through Environment Gradients</a>.</li>
</ul>
</html>"));
end FirstOrderPolicyOptimization;
