// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model LabPPO "Typed training operations for the flat walker"
  import PPO = Rumoca.ReinforcementLearning.PPO;

  function initialize
    input Integer seed[1];
    output Real parameters[1087];
  algorithm
    parameters := PPO.initialize(seed[1],51,14,16);
  end initialize;

  function act
    input Real weights[1087], features[51];
    input Integer seed[1];
    output Real sampleData[16];
  protected
    Real mean[14], value, hidden[16], action[14];
  algorithm
    (mean,value,hidden) := PPO.policy(weights,features,14,16);
    action := PPO.sampleAction(mean,seed[1]);
    sampleData := cat(1,action,{value,PPO.logProbability(action,mean)});
  end act;

  function estimate
    input Real reward[8], value[9], terminal[8];
    output Real returns[16];
  protected
    Real advantage[8], target[8];
  algorithm
    (advantage,target) := PPO.advantages(reward,value[1:8],{terminal[i] > 0 for i in 1:8},
      value[9],0.99,0.95);
    returns := cat(1,advantage,target);
  end estimate;

  function gradient
    input Real weights[1087], features[51], sampleData[16], returns[2], moments[2];
    output Real direction[1088];
  protected
    Real loss, derivative[1087];
  algorithm
    (loss,derivative) := PPO.sampleGradient(weights,features,sampleData[1:14],16,
      sampleData[16],(returns[1]-moments[1])/sqrt(moments[2]+1e-8),sampleData[15],returns[2]);
    direction := cat(1,derivative,{loss});
  end gradient;

  function update
    input Real state[3], direction[2];
    input Integer step[1];
    output Real result[3];
  protected
    Real weight[1], first[1], second[1];
  algorithm
    (weight,first,second) := PPO.adam(state[1:1],{direction[1]/max(1,sqrt(direction[2]))},
      state[2:2],state[3:3],step[1],0.001);
    result := cat(1,weight,first,second);
  end update;

  input Real w[1087]=zeros(1087), f[51]=zeros(51), s[3]=zeros(3);
  input Real reward[8]=zeros(8), value[9]=zeros(9), terminal[8]=zeros(8);
  input Real r[2]=zeros(2), moments[2]=zeros(2);
  input Integer seed[1]={42};
  output Real initialWeights[1087], sampleData[16], returns[16], direction[1088], next[3];
equation
  initialWeights = initialize(seed);
  sampleData = act(w,f,seed);
  returns = estimate(reward,value,terminal);
  direction = gradient(w,f,sampleData,r,moments);
  next = update(s,r,seed);
end LabPPO;
