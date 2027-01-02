// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
package Ascent "Reduced-order foot placement curriculum for a straight flight"
  import Rumoca.ReinforcementLearning.PPO;
  import Rumoca.ReinforcementLearning.Adam;

  function observe "Speed, support error, terrain and swing-leg feedback"
    input Real lane[4] "Number of steps, tread, rise, starting distance";
    input Real state[9] "Stride index, east, speed, stance elevation, swing peak, return, end code, reward, clearance";
    output Real features[8];
  protected
    Real climbing,dx,previous;
  algorithm
    climbing:=if state[1]>=4 and state[1]<4+lane[1] then 1 else 0;
    dx:=(lane[4]-.5*lane[2])/4;
    previous:=if state[1]<4 then -lane[4]+state[1]*dx else (state[1]-4.5)*lane[2];
    features:={1,(state[3]-.8)*3,(state[2]-previous)*10,
      (if state[1]<4 then dx else lane[2])*3-1,climbing,
      lane[3]*climbing*6,min(1,max(0,4-state[1])),state[9]*5};
  end observe;

  function stride "One controlled stance transfer, with finite push and swing clearance"
    input Real lane[4];
    input Real state[9];
    input Real action[2] "Residual propulsive acceleration and swing height";
    output Real nextState[9];
  protected
    Real dt=.38;
    Real index,dx,rise,slope,speed,x,centre,error,peak,clearance,code,reward;
  algorithm
    index:=state[1]+1;
    dx:=if index<=4 then (lane[4]-.5*lane[2])/4 else lane[2];
    centre:=if index<=4 then -lane[4]+index*dx else (index-4.5)*dx;
    rise:=if index>4 and index<=4+lane[1] then lane[3] else 0;
    slope:=rise/sqrt(dx*dx+rise*rise);
    // A tracking servo offsets part of the gravity load. Integrate the
    // residual speed with a finite propulsion budget over one support.
    speed:=max(0,min(1.45,state[3]+dt*((dx/dt-state[3])*2
      +1.35*min(1,max(-1,action[1]))-.11*9.80665*slope)));
    x:=state[2]+dt*speed;
    error:=x-centre;
    peak:=.132+.152*min(1,max(-.75,action[2]));
    clearance:=peak-rise;
    code:=if clearance<.008 then -1 else if (index>=4 and abs(error)>.5*lane[2]-.072)
      or abs(error)>.17 then -2 else if index>=6+lane[1] then 1 else 0;
    reward:=.18-6*abs(error)-1.3*abs(clearance-.045)
      -.015*(action[1]^2+action[2]^2)+(if code<0 then -.8 else if code>0 then .9 else 0);
    nextState:={index,x,speed,state[4]+rise,peak,state[6]+reward,code,reward,clearance};
  end stride;

  function actor "Deterministic mean for a first-order update"
    input Real weights[75];
    input Real features[8];
    output Real mean[2];
  protected
    Real value,hidden[6];
  algorithm
    (mean,value,hidden):=PPO.policy(weights,features,2,6);
  end actor;

  function act "Sample the library's Gaussian actor or use its mean"
    input Real weights[75];
    input Real features[8];
    input Real noise[2];
    output Real result[4];
  protected
    Real mu[2],value,hidden[6],action[2];
  algorithm
    (mu,value,hidden):=PPO.policy(weights,features,2,6);
    action:=mu+PPO.exploration*noise;
    result:={action[1],action[2],PPO.logProbability(action,mu),value};
    annotation(Documentation(info="<html>
<p>Use a 75-entry weight vector with the eight observations from
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Ascent.observe\">observe</a>. Set
<code>noise={0,0}</code> for the policy mean, or supply two noise values for
exploration. Reuse those values to repeat a sample with the same weights and features.</p>
<p>The four results are two actions, their log probability and the value estimate. Retain
all four when passing the sample to
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Ascent.gradient\">gradient</a>.</p>
</html>"));
  end act;

  function gradient
    input Real weights[75];
    input Real features[8];
    input Real sampleData[4];
    input Real returns[2];
    output Real derivatives[75];
  protected
    Real loss;
  algorithm
    (loss,derivatives):=PPO.sampleGradient(weights,features,sampleData[1:2],
      6,sampleData[3],returns[1],sampleData[4],returns[2]);
  end gradient;

  function advantage "One reverse traversal step of generalized advantage estimation"
    input Real trace[4] "Reward, value, next value, next advantage";
    output Real estimate[2];
  algorithm
    estimate[1]:=trace[1]+.98*trace[3]-trace[2]+.98*.94*trace[4];
    estimate[2]:=estimate[1]+trace[2];
  end advantage;

  function update
    input Real param[3];
    input Real sumGradient;
    input Real samples;
    input Real step;
    input Real rate;
    output Real result[3];
  protected
    Real g;
  algorithm
    g:=sumGradient/max(1,samples);
    result:=Adam.advance(param[1],min(1,max(-1,g)),param[2],param[3],rate,.9,.999,1e-6,
      {1-.9^step,1-.999^step});
  end update;
  annotation(Documentation(info="<html>
<p>Try one reduced-order stair step by passing a lane and a nine-entry state to
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Ascent.observe\">observe</a>, then
the eight features to
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Ascent.act\">act</a>. Give its first
two outputs to
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Ascent.stride\">stride</a> as the
propulsive acceleration adjustment and swing height.</p>
<p>The lane stores step count, tread, rise and starting distance. Keep it fixed when
comparing the same policy across different exploration samples.</p>
</html>"));
end Ascent;
