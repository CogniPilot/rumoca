// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package PPO "Proximal policy optimization for continuous actions"
  import Rumoca.ReinforcementLearning.Random.uniform;
  import Rumoca.ReinforcementLearning.Adam;
  constant Real policyScale = 0.8;
  constant Real exploration = 0.25;
  constant Real clip = 0.2;

  function parameterSize "Number of weights and biases in a policy checkpoint"
    input Integer observationCount;
    input Integer actionCount;
    input Integer hiddenCount;
    output Integer count;
  algorithm
    count := hiddenCount*(observationCount+1)+(actionCount+1)*(hiddenCount+1);
    annotation(Documentation(info="<html>
<p>Count the bias in each hidden unit and in each output, including the scalar value estimate.
For two observations, one action and four hidden units, the checkpoint contains <code>4*3 +
2*5 = 22</code> parameters.</p>
</html>"));
  end parameterSize;

  function advantages "Compute rollout advantages and value targets for one environment"
    input Real reward[:];
    input Real value[size(reward,1)];
    input Boolean terminal[size(reward,1)];
    input Real finalValue;
    input Real discount(min=0,max=1);
    input Real lambda(min=0,max=1);
    output Real advantage[size(reward,1)];
    output Real targetValue[size(reward,1)];
  protected
    Real nextValue;
    Real nextAdvantage;
    Real continuation;
    Real residual;
  algorithm
    nextValue := finalValue;
    nextAdvantage := 0;
    for i in size(reward,1):-1:1 loop
      continuation := if terminal[i] then 0 else discount;
      residual := reward[i] + continuation*nextValue - value[i];
      nextAdvantage := residual + continuation*lambda*nextAdvantage;
      advantage[i] := nextAdvantage;
      targetValue[i] := nextAdvantage + value[i];
      nextValue := value[i];
    end for;
    annotation(Documentation(info="<html>
<p>Pass one row of rewards, values and terminal flags in time order. A terminal flag stops
both the bootstrap and the backward advantage recurrence. A terminal reward of 3 with current
value 1 gives advantage 2 and value target 3 regardless of <code>finalValue</code>.</p>
</html>"));
  end advantages;

  function sampleLoss "Clipped actor and critic objective for one transition"
    input Real logProbability;
    input Real oldLogProbability;
    input Real advantage;
    input Real value;
    input Real oldValue;
    input Real targetValue;
    input Real entropy;
    input Real clip(min=0);
    input Real valueWeight(min=0);
    input Real entropyWeight(min=0);
    output Real loss;
  protected
    Real actorLoss;
    Real valueLoss;
  algorithm
    (,,actorLoss,valueLoss) := clippedLossTerms(logProbability-oldLogProbability,
      advantage,value,oldValue,targetValue,clip);
    loss := actorLoss + valueWeight*valueLoss - entropyWeight*entropy;
    annotation(Documentation(info="<html>
<p>Pass current and rollout log densities for the same action. The loss adds the weighted
squared value error to the clipped actor loss and subtracts the entropy bonus. Lower values
are preferred for this objective.</p>
</html>"));
  end sampleLoss;

  function clippedLossTerms "Evaluate the shared terms of the clipped actor and value losses"
    input Real logRatio;
    input Real advantage;
    input Real value;
    input Real oldValue;
    input Real target;
    input Real clip;
    output Real ratio;
    output Boolean valueUnclipped;
    output Real actorLoss;
    output Real valueLoss;
  protected
    Real clippedRatio;
    Real clippedValue;
    Real unclippedError;
    Real clippedError;
  algorithm
    ratio := exp(logRatio);
    clippedRatio := min(1+clip,max(1-clip,ratio));
    clippedValue := oldValue+min(clip,max(-clip,value-oldValue));
    unclippedError := (value-target)^2;
    clippedError := (clippedValue-target)^2;
    valueUnclipped := unclippedError >= clippedError;
    actorLoss := max(-advantage*ratio,-advantage*clippedRatio);
    valueLoss := max(unclippedError,clippedError);
    annotation(Documentation(info="<html>
<p>Pass the new log density minus the old one. The returned ratio is the exponential before
clipping. The actor uses the larger of the two negative surrogates and the critic uses the
larger squared error, selecting the ordinary error on a tie.</p>
</html>"));
  end clippedLossTerms;

  function adam "Update one parameter vector and its biased first and second moments"
    input Real parameters[:];
    input Real gradient[size(parameters,1)] "Minibatch gradient after any gradient norm clipping";
    input Real firstMoment[size(parameters,1)];
    input Real secondMoment[size(parameters,1)];
    input Integer step(min=1) "One-based update number";
    input Real rate(min=0);
    input Real beta1(min=0,max=1)=0.9;
    input Real beta2(min=0,max=1)=0.999;
    input Real epsilon(min=0)=1e-8;
    output Real nextParameters[size(parameters,1)];
    output Real nextFirstMoment[size(parameters,1)];
    output Real nextSecondMoment[size(parameters,1)];
  protected
    Real correction[2];
    Real updated[3];
  algorithm
    assert(step >= 1 and beta1 < 1 and beta2 < 1 and epsilon > 0,
      "Adam requires a positive update index and epsilon, and decay factors below one");
    correction := Adam.corrections(step,beta1,beta2);
    for i in 1:size(parameters,1) loop
      updated := Adam.advance(parameters[i],gradient[i],firstMoment[i],secondMoment[i],
        rate,beta1,beta2,epsilon,correction);
      nextParameters[i] := updated[1];
      nextFirstMoment[i] := updated[2];
      nextSecondMoment[i] := updated[3];
    end for;
    annotation(Documentation(info="<html>
<p>Initialize both moment vectors to zero and start the update counter at 1. Supply the
gradient after any norm clipping. Retain all three result vectors and increment the counter
for the next update.</p>
</html>"));
  end adam;

  function sampleAction "Draw from the fixed-variance Gaussian policy"
    input Real mean[:];
    input Integer seed;
    output Real action[size(mean,1)];
    output Integer nextSeed;
  protected
    Integer intermediate;
    Real radial;
    Real angular;
  algorithm
    nextSeed := seed;
    for i in 1:size(mean,1) loop
      (intermediate,radial) := uniform(nextSeed);
      (nextSeed,angular) := uniform(intermediate);
      action[i] := mean[i]+exploration*sqrt(-2*log(radial))*cos(2*Modelica.Constants.pi*angular);
    end for;
    annotation(Documentation(info="<html>
<p>Each coordinate adds Gaussian noise with standard deviation 0.25 to its mean. Keep the
original draw for the rollout log density, even if the environment later limits the action.
Use <code>nextSeed</code> for the next draw.</p>
</html>"));
  end sampleAction;

  function initialize "Seed the two affine layers with fan-in-scaled weights"
    input Integer seed;
    input Integer observationCount;
    input Integer actionCount;
    input Integer hiddenCount;
    output Real weights[parameterSize(observationCount,actionCount,hiddenCount)];
    output Integer nextSeed;
  protected
    Integer firstLayerSize = hiddenCount*(observationCount+1);
    Real u;
    Real firstScale = 1/sqrt(observationCount);
    Real secondScale = 1/sqrt(hiddenCount);
  algorithm
    assert(seed >= 1 and seed < 2147483647,"PPO requires a positive Park–Miller seed below 2147483647");
    nextSeed := seed;
    for i in 1:size(weights,1) loop
      (nextSeed,u) := uniform(nextSeed);
      weights[i] := (2*u-1)*(if i <= firstLayerSize then firstScale else secondScale);
    end for;
    annotation(Documentation(info="<html>
<p>Choose the observation count, action count and hidden width together. Keep these dimensions
with the flat weight vector for evaluation. Continue sampling with the returned seed to avoid
repeating initialization draws.</p>
</html>"));
  end initialize;

  function policy "Shared hidden layer with Gaussian means and a scalar value head"
    input Real weights[:];
    input Real observation[:];
    input Integer actionCount;
    input Integer hiddenCount;
    output Real mean[actionCount];
    output Real value;
    output Real hidden[hiddenCount];
  protected
    Integer featureCount = size(observation,1)+1;
    Integer firstLayerSize = hiddenCount*featureCount;
    Integer outputCount = actionCount+1;
    Real outputValues[outputCount];
  algorithm
    hidden := tanh(Rumoca.NeuralNetworks.dense(cat(1,observation,{1.0}),
      {{weights[(i-1)*featureCount+j] for j in 1:featureCount} for i in 1:hiddenCount}));
    outputValues := Rumoca.NeuralNetworks.dense(cat(1,hidden,{1.0}),
      {{weights[firstLayerSize+(i-1)*(hiddenCount+1)+j] for j in 1:hiddenCount+1}
        for i in 1:outputCount});
    mean := policyScale*tanh(outputValues[1:actionCount]);
    value := outputValues[outputCount];
    annotation(Documentation(info="<html>
<p>Supply one observation and the flat checkpoint from <code>initialize</code> or
<code>train</code>. The hidden layer uses tanh. Action means are bounded by ±0.8 and the last
output is a scalar value estimate. Sampling adds noise separately.</p>
</html>"));
  end policy;

  partial package FrozenPolicy "Inference interface for trained PPO weights"
    constant Integer observationCount(min=1);
    constant Integer actionCount(min=1);
    constant Integer hiddenCount(min=1);
    constant Real weights[hiddenCount*(observationCount+1)+(actionCount+1)*(hiddenCount+1)];

    function evaluate "Return the deterministic action and predicted state value"
      input Real observation[observationCount];
      output Real action[actionCount];
      output Real value;
    protected
      Real hidden[hiddenCount];
    algorithm
      (action,value,hidden) := policy(weights,observation,actionCount,hiddenCount);
      annotation(Documentation(info="<html>
<p>Use the checkpoint dimensions when constructing the observation. The returned action is the
policy mean, so repeated calls with the same observation and weights require no random
state.</p>
</html>"));
    end evaluate;

    annotation(Documentation(info="<html>
<p>Extend this package with the environment sizes and the final
<code>weights</code> from <a href='modelica://Rumoca.ReinforcementLearning.PPO.Trainer'>Trainer</a>.
Call <code>evaluate</code> to compute the mean action and value for one
observation. Use the same observation layout and action units as in training.</p>
</html>"));
  end FrozenPolicy;

  function logProbability "Log density of one complete pre-clipping action"
    input Real action[:];
    input Real mean[size(action,1)];
    output Real logDensity;
  algorithm
    logDensity := -0.5*sum(((action-mean)/exploration).^2)
      -0.5*size(action,1)*log(2*Modelica.Constants.pi*exploration^2);
    annotation(Documentation(info="<html>
<p>Use the action before any environment clipping. The function sums the log densities across
coordinates using a common standard deviation of 0.25. Subtract the rollout log density before
exponentiating to obtain the PPO ratio.</p>
</html>"));
  end logProbability;

  function samplePartials "Backpropagate the PPO loss to the two affine layer outputs"
    input Real weights[:];
    input Real observation[:];
    input Real action[:];
    input Integer hiddenCount;
    input Real oldLogDensity;
    input Real advantage;
    input Real oldValue;
    input Real target;
    output Real loss;
    output Real hiddenFeatures[hiddenCount+1];
    output Real hiddenSlope[hiddenCount];
    output Real headSlope[size(action,1)+1];
  protected
    Integer actionCount = size(action,1);
    Integer featureCount = size(observation,1)+1;
    Integer firstLayerSize = hiddenCount*featureCount;
    Integer outputCount = actionCount+1;
    Real mean[actionCount];
    Real value;
    Real hidden[hiddenCount];
    Real logDensity;
    Real ratio;
    Real logSlope;
    Real valueSlope;
    Real actorLoss;
    Real valueLoss;
    Boolean valueUnclipped;
  algorithm
    (mean,value,hidden) := policy(weights,observation,actionCount,hiddenCount);
    logDensity := logProbability(action,mean);
    (ratio,valueUnclipped,actorLoss,valueLoss) := clippedLossTerms(logDensity-oldLogDensity,
      advantage,value,oldValue,target,clip);
    loss := actorLoss + valueLoss;
    logSlope := if (advantage >= 0 and ratio > 1+clip) or
      (advantage < 0 and ratio < 1-clip) then 0 else -advantage*ratio;
    valueSlope := if valueUnclipped then 2*(value-target) else 0;
    headSlope := cat(1,logSlope*((action-mean)/exploration^2) .*
      (policyScale*(ones(actionCount)-(mean/policyScale).^2)),{valueSlope});
    hiddenFeatures := cat(1,hidden,{1.0});
    hiddenSlope := {sum(headSlope[i]*weights[firstLayerSize+(i-1)*(hiddenCount+1)+j]
      for i in 1:outputCount)*(1-hidden[j]^2) for j in 1:hiddenCount};
    annotation(Documentation(info="<html>
<p>The returned hidden features include a final bias entry of one. The hidden slopes exclude
this constant, while the head slopes include one entry per action and one for the critic. The
loss sums actor and value terms with equal weight.</p>
</html>"));
  end samplePartials;

  function sampleGradient "Reference reverse derivative for an individual transition"
    input Real weights[:];
    input Real observation[:];
    input Real action[:];
    input Integer hiddenCount;
    input Real oldLogDensity;
    input Real advantage;
    input Real oldValue;
    input Real target;
    output Real loss;
    output Real gradient[size(weights,1)];
  protected
    Integer actionCount = size(action,1);
    Integer featureCount = size(observation,1)+1;
    Integer firstLayerSize = hiddenCount*featureCount;
    Integer outputCount = actionCount+1;
    Real features[featureCount];
    Real hiddenFeatures[hiddenCount+1];
    Real hiddenSlope[hiddenCount];
    Real headSlope[size(action,1)+1];
  algorithm
    (loss,hiddenFeatures,hiddenSlope,headSlope) := samplePartials(
      weights,observation,action,hiddenCount,oldLogDensity,advantage,oldValue,target);
    features := cat(1,observation,{1.0});
    gradient := zeros(size(weights,1));
    for i in 1:hiddenCount loop
      gradient[(i-1)*featureCount+1:i*featureCount] := hiddenSlope[i]*features;
    end for;
    for i in 1:outputCount loop
      gradient[firstLayerSize+(i-1)*(hiddenCount+1)+1:firstLayerSize+i*(hiddenCount+1)] :=
        headSlope[i]*hiddenFeatures;
    end for;
    annotation(Documentation(info="<html>
<p>Supply the stored rollout log density and value alongside the sampled action. The gradient
follows the same flat layout as the input weights. For a numerical comparison, perturb a
single weight away from a clipping boundary while keeping the rollout data fixed.</p>
</html>"));
  end sampleGradient;

  function train "Collect rollouts and update the native actor and critic"
    input Reset reset;
    input Step step;
    input Integer stateCount;
    input Integer observationCount;
    input Integer actionCount;
    input Integer hiddenCount;
    input Integer seed;
    input Integer worlds(min=1);
    input Integer rolloutSteps(min=2);
    input Integer updates(min=1);
    input Integer epochs(min=1);
    output Real weights[parameterSize(observationCount,actionCount,hiddenCount)];
    output Real meanReward[updates];
    output Real meanLoss[updates];
    output Real weightChange;
    output Real headWeightChange[2] "Actor head and value head parameter changes";
    output Integer completedTransitions;
    output Integer stepFailures;
  protected
    Integer randomState;
    Integer resetSeed;
    Real resetDraw;
    Integer parameterCount = size(weights,1);
    Integer adamStep;
    Real initialWeights[parameterCount];
    Real first[parameterCount];
    Real second[parameterCount];
    Real state[worlds,stateCount];
    Real currentObservation[worlds,observationCount];
    Real worldState[stateCount];
    Real worldObservation[observationCount];
    Real worldAdvantage[rolloutSteps];
    Real worldTarget[rolloutSteps];
    Real observation[worlds,rolloutSteps,observationCount];
    Real actions[worlds,rolloutSteps,actionCount];
    Real reward[worlds,rolloutSteps];
    Real value[worlds,rolloutSteps];
    Real oldLogDensity[worlds,rolloutSteps];
    Boolean terminal[worlds,rolloutSteps];
    Real advantage[worlds,rolloutSteps];
    Real target[worlds,rolloutSteps];
    Real mean[actionCount];
    Real action[actionCount];
    Real hidden[hiddenCount];
    Real finalValue;
    Real average;
    Real deviation;
    Real transitionLoss;
    Real sumLoss;
    Real direction[parameterCount];
    Real gradient[parameterCount];
    Real gradientNorm;
    Boolean succeeded;
    Integer firstLayerSize = hiddenCount*(observationCount+1);
    Integer samples = worlds*rolloutSteps;
    Integer actorEnd = firstLayerSize+actionCount*(hiddenCount+1);
  algorithm
    assert(min({stateCount,observationCount,actionCount,hiddenCount,worlds,updates,epochs}) > 0
      and rolloutSteps >= 2,"PPO requires positive sizes and at least two rollout steps");
    (weights,randomState) := initialize(seed,observationCount,actionCount,hiddenCount);
    resetSeed := randomState;
    initialWeights := weights;
    first := zeros(parameterCount);
    second := zeros(parameterCount);
    adamStep := 0;
    completedTransitions := 0;
    stepFailures := 0;
    for world in 1:worlds loop
      (resetSeed,resetDraw) := uniform(resetSeed);
      (worldState,worldObservation) := reset(stateCount,observationCount,resetSeed);
      state[world,:] := worldState;
      currentObservation[world,:] := worldObservation;
    end for;
    observation := zeros(worlds,rolloutSteps,observationCount);
    actions := zeros(worlds,rolloutSteps,actionCount);
    value := zeros(worlds,rolloutSteps);
    reward := zeros(worlds,rolloutSteps);
    oldLogDensity := zeros(worlds,rolloutSteps);
    terminal := fill(false,worlds,rolloutSteps);
    advantage := zeros(worlds,rolloutSteps);
    target := zeros(worlds,rolloutSteps);
    meanReward := zeros(updates);
    meanLoss := zeros(updates);
    for update in 1:updates loop
      for world in 1:worlds loop
        worldState := state[world,:];
        worldObservation := currentObservation[world,:];
        for frame in 1:rolloutSteps loop
          observation[world,frame,:] := worldObservation;
          (mean,value[world,frame],hidden) := policy(weights,worldObservation,actionCount,hiddenCount);
          (action,randomState) := sampleAction(mean,randomState);
          actions[world,frame,:] := action;
          oldLogDensity[world,frame] := logProbability(action,mean);
          (worldState,worldObservation,reward[world,frame],terminal[world,frame],succeeded) :=
            step(worldState,action,observationCount);
          completedTransitions := completedTransitions+1;
          if not succeeded then
            stepFailures := stepFailures+1;
          end if;
          if terminal[world,frame] then
            (resetSeed,resetDraw) := uniform(resetSeed);
            (worldState,worldObservation) := reset(stateCount,observationCount,resetSeed);
          end if;
        end for;
        state[world,:] := worldState;
        currentObservation[world,:] := worldObservation;
        (mean,finalValue,hidden) := policy(weights,worldObservation,actionCount,hiddenCount);
        (worldAdvantage,worldTarget) := advantages(
          reward[world,:],value[world,:],terminal[world,:],finalValue,0.99,0.95);
        advantage[world,:] := worldAdvantage;
        target[world,:] := worldTarget;
      end for;
      meanReward[update] := sum(reward)/samples;
      average := sum(advantage)/samples;
      deviation := sqrt(sum((advantage-fill(average,worlds,rolloutSteps)).^2)/samples+1e-8);
      for epoch in 1:epochs loop
        gradient := zeros(parameterCount);
        sumLoss := 0;
        for world in 1:worlds loop
          for frame in 1:rolloutSteps loop
            (transitionLoss,direction) := sampleGradient(weights,observation[world,frame,:],
              actions[world,frame,:],hiddenCount,oldLogDensity[world,frame],
              (advantage[world,frame]-average)/deviation,value[world,frame],target[world,frame]);
            gradient := gradient+direction;
            sumLoss := sumLoss+transitionLoss;
          end for;
        end for;
        gradient := gradient/samples;
        gradientNorm := sqrt(gradient*gradient);
        adamStep := adamStep+1;
        (weights,first,second) := adam(weights,gradient/max(1,gradientNorm),first,second,adamStep,0.001);
        meanLoss[update] := sumLoss/samples;
      end for;
    end for;
    weightChange := sqrt(sum((weights-initialWeights).^2));
    headWeightChange := {sqrt(sum((weights[firstLayerSize+1:actorEnd]
      -initialWeights[firstLayerSize+1:actorEnd]).^2)),
      sqrt(sum((weights[actorEnd+1:parameterCount]-initialWeights[actorEnd+1:parameterCount]).^2))};
    annotation(Documentation(info="<html>
<p>Provide reset and transition functions plus the environment dimensions. Each update
collects <code>worlds*rolloutSteps</code> transitions before the optimizer passes. Check
<code>stepFailures</code> before interpreting mean reward. <code>completedTransitions</code>
includes calls that reported failure.</p>
</html>"));
  end train;

  partial model Trainer "Train a Gaussian actor and a value network on a Modelica environment"
    replaceable partial function reset = Reset;
    replaceable partial function step = Step;
    constant Integer stateCount(min=1);
    constant Integer observationCount(min=1);
    constant Integer actionCount(min=1);
    parameter Integer hiddenCount(min=1) = 16 "Width shared by the actor and critic" annotation(Evaluate=true);
    parameter Integer seed = 42 "Reproducible initialization and action sampling";
    parameter Integer worlds(min=1) = 2 "Independent environment states" annotation(Evaluate=true);
    parameter Integer rolloutSteps(min=2) = 8 "Control transitions per environment and update" annotation(Evaluate=true);
    parameter Integer updates(min=1) = 2 "Rollout batches collected during training" annotation(Evaluate=true);
    parameter Integer epochs(min=1) = 2 "Full-batch optimizer passes per rollout" annotation(Evaluate=true);
    output Real weights[hiddenCount*(observationCount+1)+(actionCount+1)*(hiddenCount+1)];
    output Real meanReward[updates];
    output Real meanLoss[updates];
    output Real weightChange;
    output Real headWeightChange[2] "Actor head and value head parameter changes";
    output Real completedTransitions;
    output Real stepFailures;
  protected
    function run
      input Integer stateCount;
      input Integer observationCount;
      input Integer actionCount;
      input Integer hiddenCount;
      input Integer seed;
      input Integer worlds;
      input Integer rolloutSteps;
      input Integer updates;
      input Integer epochs;
      output Real weights[parameterSize(observationCount,actionCount,hiddenCount)];
      output Real meanReward[updates];
      output Real meanLoss[updates];
      output Real weightChange;
      output Real headWeightChange[2];
      output Real transitions;
      output Real failures;
    protected
      Integer count;
      Integer failed;
    algorithm
      (weights,meanReward,meanLoss,weightChange,headWeightChange,count,failed) :=
        train(function reset(),function step(),stateCount,observationCount,actionCount,hiddenCount,
          seed,worlds,rolloutSteps,updates,epochs);
      transitions := count;
      failures := failed;
    end run;
  equation
    (weights,meanReward,meanLoss,weightChange,headWeightChange,completedTransitions,stepFailures) =
      run(stateCount,observationCount,actionCount,hiddenCount,seed,worlds,rolloutSteps,updates,epochs);
    annotation(Documentation(info="<html>
<p>Extend this model with your environment sizes and redeclare
<code>reset</code> and <code>step</code>. Simulate to time zero to run
training, which advances the environment explicitly inside each rollout.</p>
<p>The run collects <code>worlds * rolloutSteps * updates</code> control
transitions. <code>meanReward</code> reports reward per transition for each
batch. <code>meanLoss</code> reports the mean loss evaluated during the last
optimizer pass on each batch. <code>stepFailures</code> reports the count of
steps whose <code>succeeded</code> flag was false.</p>
<p>See <a href='modelica://Rumoca.ReinforcementLearning.Examples.PointControl'>PointControl</a>
for a complete model.</p>
</html>"));
  end Trainer;

  annotation(Documentation(info="<html>
<p>Proximal policy optimization alternates between collecting transitions
from the current policy and updating the policy with the clipped objective.</p>
<h4>Typical use</h4>
<p>Extend <a href='modelica://Rumoca.ReinforcementLearning.PPO.Trainer'>Trainer</a>
to train a continuous-action policy. Use
<a href='modelica://Rumoca.ReinforcementLearning.PPO.policy'>policy</a> with
the resulting weights to evaluate the deterministic mean action and value.
For an environment with fixed calibration data, call
<a href='modelica://Rumoca.ReinforcementLearning.PPO.train'>train</a> and bind
that data to the environment function in a partial application.</p>
<h4>Algorithm</h4>
<p>The actor and critic share one tanh hidden layer. The actor samples a
Gaussian with fixed standard deviation 0.25 and a mean scaled to &plusmn;0.8.
The critic predicts one value. Training uses generalized advantage estimation
with discount 0.99 and trace decay 0.95, a clipping width of 0.2, and
full-batch Adam with a learning rate of 0.001. Terminal transitions cut off
bootstrapping.</p>
<h4>References</h4>
<ul>
<li><a href='https://arxiv.org/abs/1707.06347'>Schulman et al. (2017), Proximal Policy Optimization Algorithms</a></li>
<li><a href='https://arxiv.org/abs/1506.02438'>Schulman et al. (2016), High-Dimensional Continuous Control Using Generalized Advantage Estimation</a></li>
</ul>
</html>"));
end PPO;
