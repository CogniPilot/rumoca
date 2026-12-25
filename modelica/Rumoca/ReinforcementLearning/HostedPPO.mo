// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package HostedPPO "PPO updates for externally stepped continuous environments"
  constant Integer features = 32 "Observation capacity";
  constant Integer actions = 32 "Action capacity";
  constant Integer horizon = 48 "Maximum transitions in one episode";
  constant Integer coefficients = (actions+1)*features;

  function actionFromObservation "Evaluate one held policy output with supplied exploration noise"
    input Real weights[features];
    input Real observation[features];
    input Real perturbation;
    input Boolean linear;
    output Real action;
  protected
    Real mean;
  algorithm
    mean := weights*observation + perturbation;
    action := if linear then mean else tanh(mean);
  end actionFromObservation;

  function episodeGradient "Accumulate the actor and critic gradient for a finite episode"
    input Real weights[actions+1,features];
    input Real oldWeights[actions+1,features];
    input Real observation[horizon,features];
    input Real noise[horizon,actions] "Standardized noise used by the behavior policy";
    input Real reward[horizon];
    input Integer count(min=1,max=horizon);
    input Real sigma(min=Modelica.Constants.small);
    input Real prior[actions+1,features];
    output Real gradient[actions+1,features];
  protected
    Real oldValue[horizon];
    Real advantage[horizon];
    Real target[horizon];
    Real shift[actions];
    Real logRatio;
    Real ratio;
    Real value;
    Real actorLoss;
    Real valueLoss;
    Real slope;
    Real actorSlope[actions];
    Boolean valueUnclipped;
  algorithm
    oldValue := observation*oldWeights[actions+1,:];
    (advantage,target) := PPO.advantages(reward,oldValue,{i >= count for i in 1:horizon},0,0.99,0.95);
    gradient := prior;
    for i in 1:horizon loop
      if i > count then
        break;
      end if;
      shift := ((weights[1:actions,:]-oldWeights[1:actions,:])*observation[i,:])/sigma;
      // The same tanh transform of a sampled action cancels out of the likelihood ratio.
      logRatio := shift*noise[i,:]-0.5*(shift*shift);
      value := weights[actions+1,:]*observation[i,:];
      (ratio,valueUnclipped,actorLoss,valueLoss) := PPO.clippedLossTerms(
        logRatio,advantage[i],value,oldValue[i],target[i],PPO.clip);
      slope := if (advantage[i] >= 0 and ratio > 1+PPO.clip) or
        (advantage[i] < 0 and ratio < 1-PPO.clip) then 0 else -advantage[i]*ratio;
      actorSlope := (slope/sigma)*(noise[i,:]-shift);
      for j in 1:actions loop
        gradient[j,:] := gradient[j,:]+actorSlope[j]*observation[i,:];
      end for;
      if valueUnclipped then
        gradient[actions+1,:] := gradient[actions+1,:]+2*(value-target[i])*observation[i,:];
      end if;
    end for;
    annotation(Inline=false);
  end episodeGradient;

  model Update "Accumulate finite episodes or apply a full-batch PPO update"
    input Real weights[coefficients] = zeros(coefficients);
    input Real oldWeights[coefficients] = zeros(coefficients);
    input Real observation[horizon,features] = zeros(horizon,features);
    input Real noise[horizon,actions] = zeros(horizon,actions);
    input Real reward[horizon] = zeros(horizon);
    input Real count = 1 "Transition count in the supplied episode";
    input Real sigma = 0.2;
    input Real prior[coefficients] = zeros(coefficients);
    input Real first[coefficients] = zeros(coefficients);
    input Real second[coefficients] = zeros(coefficients);
    input Real stepNumber = 1;
    input Real batchSize = 1;
    output Real gradient[coefficients];
    output Real nextWeights[coefficients];
    output Real nextFirst[coefficients];
    output Real nextSecond[coefficients];
  protected
    Real accumulated[actions+1,features];
    Real direction[coefficients];
  equation
    accumulated = episodeGradient(
      {{weights[(i-1)*features+j] for j in 1:features} for i in 1:actions+1},
      {{oldWeights[(i-1)*features+j] for j in 1:features} for i in 1:actions+1},
      observation,noise,reward,integer(count),sigma,
      {{prior[(i-1)*features+j] for j in 1:features} for i in 1:actions+1});
    gradient = {accumulated[div(i-1,features)+1,mod(i-1,features)+1] for i in 1:coefficients};
    direction = prior/max(batchSize,sqrt(prior*prior));
    (nextWeights,nextFirst,nextSecond) = PPO.adam(weights,direction,first,second,integer(stepNumber),0.001);
  end Update;

  annotation(Documentation(info="<html>
<p>Use <code>Update</code> when existing simulators own their reset and step calls.
The host supplies complete finite-horizon episodes and freezes the behavior
weights across optimizer passes. The last transition ends the episode.</p>
<p>Each actor row represents a linear Gaussian mean with fixed standard deviation.
An actuator can apply a fixed transform such as tanh to the sampled action.
The final row is the linear value function. Pad unused rows, columns and
transitions with zero. Accumulate episode gradients by passing the previous
output as <code>prior</code>. After the last episode, set the complete gradient,
batch size, Adam moments and one-based step number to obtain the new weights.</p>
</html>"));
end HostedPPO;
