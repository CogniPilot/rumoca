// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


within RumPakStd.Worlds.MovingCompany;
model ReplayAudio "One audio control frame for a continuous span of recorded poses"
  input Real clockSeconds(unit="s"), elapsed(unit="s");
  input Real fullCarry "1 for an A3 policy performance, 0 for a training sample";
  input Real beginReplay "One pulse at the start of playback";
  input Real boxGap(unit="m"), previousGap(unit="m"), travel(unit="m");
  input Real armSpeed(unit="rad/s"), priorSpeed(unit="m/s"), priorDown(unit="m/s");
  input Real groundedBefore, impactAge(unit="s"), liftAge(unit="s");
  input Real leftGap(unit="m"), rightGap(unit="m");
  input Real leftBefore(unit="m"), rightBefore(unit="m");
  input Real leftWasUp, rightWasUp, leftPeakBefore, rightPeakBefore;
  input Real raisedBefore(unit="s"), firstFootBefore, whistledBefore;
  output Real greeting, whistle "Nonzero pulses start the speaker clips";
  output Real left, right, kick, land, lift "Contact gains for one-shot emitters";
  output Real drag, dragPitch, servo, servoPitch, leftPitch, rightPitch;
  output Real grounded, speed, down, leftUp, rightUp, leftPeak, rightPeak;
  output Real raised(unit="s"), firstFoot, whistled;
protected
  Real dt, continuous, foot;
equation
  dt = max(elapsed, 0.0001);
  continuous = noEvent(if elapsed > 0 and elapsed <= 0.18 then 1 else 0);
  speed = continuous*travel/dt;
  down = continuous*(previousGap-boxGap)/dt;
  grounded = noEvent(if boxGap <= (if groundedBefore>0 then 0.028 else 0.012) then 1 else 0);
  land = noEvent(if groundedBefore<0.5 and grounded>0 and max(down,priorDown)>0.2 and impactAge>0.14
    then continuous*min(1,0.24+0.38*max(down,priorDown)) else 0);
  lift = noEvent(if groundedBefore>0 and grounded<0.5 and down < -0.055 and liftAge>0.3
    then continuous*min(1,0.43-0.35*down) else 0);
  kick = noEvent(if grounded>0 and land<0.001 and speed-priorSpeed>0.105 and impactAge>0.18
    then continuous*min(1,0.25+0.65*(speed-priorSpeed)) else 0);
  drag = grounded*min(0.6,max(0,(speed-0.045)*0.68));
  dragPitch = 0.7+min(1.1,speed);
  servo = continuous*0.13*min(1,max(0,armSpeed-0.25)/2);
  servoPitch = 0.8+min(1,armSpeed*0.25);
  leftPeak = continuous*max((leftBefore-leftGap)/dt,leftPeakBefore*exp(-dt/0.09));
  rightPeak = continuous*max((rightBefore-rightGap)/dt,rightPeakBefore*exp(-dt/0.09));
  leftUp = noEvent(if leftGap>0.022 then 1 else if leftGap<=0.009 then 0 else continuous*leftWasUp);
  rightUp = noEvent(if rightGap>0.022 then 1 else if rightGap<=0.009 then 0 else continuous*rightWasUp);
  left = noEvent(if leftWasUp>0 and leftUp<0.5 and leftPeak>0.055 then min(1,0.27+0.87*leftPeak) else 0);
  right = noEvent(if rightWasUp>0 and rightUp<0.5 and rightPeak>0.055 then min(1,0.27+0.87*rightPeak) else 0);
  leftPitch = 1.01-left*0.145;
  rightPitch = 1.01-right*0.145;
  greeting = noEvent(if beginReplay>0 and clockSeconds<0.18 then fullCarry else 0);
  raised = noEvent(if boxGap>0.5 then continuous*(raisedBefore+dt) else 0);
  foot = noEvent(if left>0 then 1 else if right>0 then -1 else 0);
  firstFoot = noEvent(if raised<=0 then 0 else if abs(firstFootBefore)>0 then firstFootBefore else foot);
  whistle = noEvent(if raised>0.65 and firstFoot*foot<0 and whistledBefore<0.5 and clockSeconds>3
    then fullCarry*0.82 else 0);
  whistled = max(whistledBefore,whistle);
  annotation(Documentation(info="<html><p>Apply at each pose with elapsed zero on a seek or
    reset. Feed the previous outputs back for the next pose. The contact estimates use the
    sole and box support gaps. The greeting starts each full replay and a whistle follows
    alternating steps with a raised carton. The ECS audio system binds the output names to media, including Kokoro speech, through its emitters.</p></html>"));
end ReplayAudio;
