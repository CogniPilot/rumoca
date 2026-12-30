// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.UnitreeG1;
model Walk "Interactive G1 walking in a selected Earth world"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    redeclare model PlatformType = Walker,
    system(velocity=pace, yawRate=spin, bend=lowering));
  input Real stride(min=-1,max=1)=0 "Signed forward command";
  input Real turn(min=-1,max=1)=0 "Positive turns left";
  input Real brisk(min=0,max=1)=0 "Longer, faster steps";
  input Real crouch(min=0,max=1)=0 "Lower the pelvis on bent knees";
  output Real speed(unit="m/s")=system.speed;
  output Real distance(unit="m")=system.distance;
  output Real steps=system.steps;
  output Real pelvisHeight(unit="m")=system.pelvisHeight;
  output Real blocked=system.blocked;
protected
  Real pace(unit="m/s",start=0,fixed=true);
  Real spin(unit="rad/s",start=0,fixed=true);
  Real lowering(start=0,fixed=true);
equation
  der(pace)=(stride*(0.76+0.39*brisk)*(1-0.45*lowering)-pace)/0.11;
  der(spin)=(1.65*turn-spin)/0.085;
  der(lowering)=(crouch-lowering)/0.13;
end Walk;
