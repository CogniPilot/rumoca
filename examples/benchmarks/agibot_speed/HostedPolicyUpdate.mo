// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within;
model HostedPolicyUpdate "Resident HostedPPO full-batch update for fixed-length episodes"
  import Rumoca.ReinforcementLearning.PPO;

  constant Integer decisions = 6;

  function predict "Standardized actor mean shift or current and behavior values"
    input Real weights[32], frozen[32], observation[32];
    input Boolean critic;
    output Real prediction[2];
  algorithm
    if critic then
      prediction := {weights*observation, frozen*observation};
    else
      prediction := {((weights-frozen)*observation)/0.05, 0};
    end if;
  end predict;

  function episode "Treat the final transition as terminal, as in HostedPPO.episodeGradient"
    input Real rewards[:], baseline[size(rewards,1)];
    output Real estimates[2*size(rewards,1)];
  protected
    Real advantage[size(rewards,1)], target[size(rewards,1)];
  algorithm
    (advantage,target) := PPO.advantages(rewards,baseline,{i == size(rewards,1) for i in 1:size(rewards,1)},0,0.99,0.95);
    estimates[1:size(rewards,1)] := advantage;
    estimates[size(rewards,1) + 1:2*size(rewards,1)] := target;
  end episode;

  function partials "Clipped Gaussian policy and value slopes from HostedPPO.episodeGradient"
    input Real shift[29], noise[29], advantage, value, oldValue, target;
    output Real slopes[30];
  protected
    Real logRatio, ratio, actorLoss, valueLoss, slope;
    Boolean valueUnclipped;
  algorithm
    logRatio := shift*noise - 0.5*(shift*shift);
    (ratio,valueUnclipped,actorLoss,valueLoss) := PPO.clippedLossTerms(
      logRatio,advantage,value,oldValue,target,PPO.clip);
    slope := if (advantage >= 0 and ratio > 1+PPO.clip) or
      (advantage < 0 and ratio < 1-PPO.clip) then 0 else -advantage*ratio;
    slopes[1:29] := (slope/0.05)*(noise-shift);
    slopes[30] := if valueUnclipped then 2*(value-target) else 0;
  end partials;

  function coefficientGradient "Continue one coefficient in decision order for the next episode"
    input Real previousGradient, slopes[:], features[size(slopes,1)];
    output Real gradient;
  algorithm
    gradient := previousGradient;
    for i in 1:size(slopes,1) loop
      gradient := gradient + slopes[i]*features[i];
    end for;
  end coefficientGradient;

  function batchDivisor "Clip the norm of the mean gradient to one as in HostedPPO.Update"
    input Real gradient[960], transitions;
    output Real divisor;
  algorithm
    divisor := max(transitions,sqrt(gradient*gradient));
  end batchDivisor;

  function update "Adam on a single parameter with persistent first and second moments"
    input Real weight, first, second, gradient, divisor;
    input Integer step;
    output Real result[3];
  protected
    Real nextWeight[1], nextFirst[1], nextSecond[1];
  algorithm
    (nextWeight,nextFirst,nextSecond) := PPO.adam({weight},{gradient/divisor},{first},{second},step,0.001);
    result := {nextWeight[1],nextFirst[1],nextSecond[1]};
  end update;

  input Real weights[32] = zeros(32), frozen[32] = zeros(32), observation[32] = zeros(32);
  input Boolean critic = false;
  input Real rewards[decisions] = zeros(decisions), baseline[decisions] = zeros(decisions);
  input Real shift[29] = zeros(29), noise[29] = zeros(29);
  input Real advantage = 0, value = 0, oldValue = 0, target = 0;
  input Real previousGradient = 0, slopes[decisions] = zeros(decisions), features[decisions] = zeros(decisions);
  input Real transitions = 144;
  input Real gradient[960] = zeros(960);
  input Real weight = 0, first = 0, second = 0, currentGradient = 0, divisor = 144;
  input Integer step = 1;
  output Real prediction[2], estimates[2*decisions], derivatives[30], coefficient, normalization, updated[3];
protected
  Clock epoch = Clock(1, 50);
equation
  when epoch then
    prediction = predict(sample(weights),sample(frozen),sample(observation),sample(critic));
    estimates = episode(sample(rewards),sample(baseline));
    derivatives = partials(sample(shift),sample(noise),sample(advantage),sample(value),sample(oldValue),sample(target));
    coefficient = coefficientGradient(sample(previousGradient),sample(slopes),sample(features));
    normalization = batchDivisor(sample(gradient),sample(transitions));
    updated = update(sample(weight),sample(first),sample(second),sample(currentGradient),sample(divisor),sample(step));
  end when;
end HostedPolicyUpdate;
