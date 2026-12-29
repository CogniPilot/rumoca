// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Microduck;
model Look "Stand on the selected terrain and operate the head servos"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    redeclare model PlatformType = System,
    system(head={.32*neck,.45*pitch,.38*turn,.72*roll,2*bill-1}));
  input Real neck(min=-1,max=1)=0;
  input Real pitch(min=-1,max=1)=0;
  input Real turn(min=-1,max=1)=0;
  input Real roll(min=-1,max=1)=0;
  input Real bill(min=0,max=1)=0;
  output Real neckAngle(unit="rad")=system.angle[1];
  output Real elevation(unit="rad")=system.angle[2];
  output Real bearing(unit="rad")=system.angle[3];
  output Real tilt(unit="rad")=system.angle[4];
  output Real opening(unit="rad")=system.angle[5];
  output Real servoSpeed(unit="rad/s")=system.motion;
  output Real charge=system.charge;
end Look;
