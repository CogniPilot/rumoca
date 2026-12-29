// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
model FitOperators "Activation, regression and optimization around batched matrix products"
  input Real product=0, bias=0, weight=0, paired=0, mirrorPenalty=0;
  input Integer activation=0, actions=1, step=1;
  input Real totals[2]=zeros(2);
  input Real prediction=0, target=0, reflected=0, scale=0;
  input Real gradient=0, sumSquares=0, normLimit=0, elementLimit=0;
  input Real value=0, first=0, second=0, rate=0, beta1=0, beta2=0, epsilon=1e-8;
  output Real affine[2], negative;
  output Real pair[2], factors[2], lossAndGradient[3], clipped, correction[2], updated[3];
  input Real signal=0, mean=0, variance=1, limit=10, draw=0, deviation=0;
  input Real linearization[2]={0,1}, previous=0;
  output Real feature[2], bounded[2], action, pulled;
  input Boolean terminated=false, reset=false;
  input Real reward=0, bootstrap=0, following=0, gamma=0.99, lambda=0.95;
  input Real decay=0, total=0, floorVariance=1e-6;
  input Integer batch=1;
  output Real averaged, returnTarget, valueError[2], stats[2], errors[2], quality[2];
  input Real channel[3]=zeros(3), hyper[4]=zeros(4);
  output Real mapped;
  output Real moments[3], active[3], pullback, direction[2], accelerated[3];
equation
  moments = ActorFit.layerStats(totals,actions,epsilon);
  active = ActorFit.normalizedSilu(channel,moments);
  pullback = ActorFit.layerPull(signal,active[2],moments,totals,actions);
  direction = Adam.lookAhead(first,gradient,beta1,{correction[1],signal});
  mapped = ActorFit.orthogonalize(activation,value,gradient,channel);
  accelerated = Adam.nesterov({value,gradient,first,second},hyper,channel);
  affine = ActorFit.activationInput({product,bias});
  negative = ActorFit.exponentialMinusOne(affine[2]);
  pair = ActorFit.activationOutput(affine[1],negative,activation);
  factors = ActorFit.weights(weight,paired,totals,actions,mirrorPenalty);
  lossAndGradient = ActorFit.objective(prediction,target,reflected,scale,factors);
  clipped = ActorFit.clip(gradient,sumSquares,normLimit,elementLimit);
  correction = Adam.corrections(step,beta1,beta2);
  updated = Adam.advance(value,clipped,first,second,rate,beta1,beta2,epsilon,correction);
  feature = PolicyWindow.normalize(signal,mean,variance,epsilon,limit);
  bounded = PolicyWindow.bounded(signal,limit);
  action = PolicyWindow.explore(prediction,deviation,draw);
  pulled = PolicyWindow.pull(linearization,previous);
  averaged = PolicyWindow.average(previous,value,decay);
  returnTarget = ValueFit.lambdaReturn(reward,bootstrap,following,terminated,reset,gamma,lambda);
  valueError = ValueFit.objective(batch,prediction,target);
  errors = ValueFit.qualityContribution(prediction,target,total,batch);
  quality = ValueFit.quality(batch,totals);
  stats = ValueFit.updateStatistics(mean,variance,total,sumSquares,batch,rate,floorVariance);
end FitOperators;
