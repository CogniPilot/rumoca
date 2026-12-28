// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
model AscentOperators "Pure operators for the footstep curriculum"
  import Targets = Rumoca.ReinforcementLearning.ActionTargets;
  input Real state[9]=zeros(9),lane[4]={6,.32,.15,1.35},command[2]=zeros(2);
  input Real features[8]=zeros(8),noise[2]=zeros(2);
  input Real weights[75]=zeros(75),draw[4]=zeros(4),target[2]=zeros(2);
  input Real trace[4]=zeros(4),param[3]=zeros(3);
  input Real total=0,samples=1,step=1,rate=.003;
  input Real a=0,b=0,c=0,d=0,e=0,f=0;
  input Integer width=2,active=1;
  output Real norm,limit,rms,gain,coordinate[2],clipped[2];
  output Real mean[2];
  output Real nextState[9],obs[8],decision[4],derivatives[75],estimate[2],updated[3];
equation
  norm=Targets.rowNorm(command);
  limit=Targets.normLimit(a,b,c);
  rms=Targets.physicalRms(a,b,active,width);
  gain=Targets.stepGain(a,b);
  coordinate=Targets.coordinate(a,b,c,d,e,f);
  clipped=Targets.clipCotangent(command,a,b);
  mean=Ascent.actor(weights,features);
  obs=Ascent.observe(lane,state);
  nextState=Ascent.stride(lane,state,command);
  decision=Ascent.act(weights,features,noise);
  derivatives=Ascent.gradient(weights,features,draw,target);
  estimate=Ascent.advantage(trace);
  updated=Ascent.update(param,total,samples,step,rate);
end AscentOperators;
