// SPDX-License-Identifier: Apache-2.0
within ;
model ContactPair "Unpowered two-hand reaction test with no support beneath the box"
  extends RumPakStd.Worlds.MovingCompany.AgibotHandling(
    rig=AgibotA3UltraP1.Data(),robot(useCoupledContact=false),
    world(cartonSize=RumPakStd.Worlds.MovingCompany.Layout.cartonSizes[6,:]),
    carton(p_start={-0.9123,0,0.78}));
end ContactPair;

model ContactSensitivity "Torque sensitivity at the initial two-hand contact pose"
  parameter Real torque(unit="N.m") = 0 annotation(Evaluate=false);
  parameter AgibotA3UltraP1.Data p1;
  extends RumPakStd.Worlds.MovingCompany.AgibotHandling(
    rig=p1,robot(useCoupledContact=false),
    command=cat(1,zeros(31),{torque},zeros(19)),
    world(cartonSize=RumPakStd.Worlds.MovingCompany.Layout.cartonSizes[6,:]),
    carton(p_start={-0.9123,0,0.78}));
end ContactSensitivity;

model ClearPair "Same pose as ContactPair with an extra 5 mm gap"
  extends RumPakStd.Worlds.MovingCompany.AgibotHandling(
    rig=AgibotA3UltraP1.Data(),robot(useCoupledContact=false),
    world(cartonSize=RumPakStd.Worlds.MovingCompany.Layout.cartonSizes[6,:]),
    carton(p_start={-0.9073,0,0.78}));
end ClearPair;

model SoleCompression "Passive feet with a known 1 mm initial compression"
  extends RumPakStd.Worlds.MovingCompany.AgibotHandling(
    rig=AgibotA3UltraP1.Data(),robot(useCoupledContact=false),
    startPose=approachPose(rig,RumPakStd.Worlds.MovingCompany.Layout.approach,-0.001));
end SoleCompression;

model CoupledContact "The same robot with the full unilateral solver"
  extends RumPakStd.Worlds.MovingCompany.AgibotHandling(rig=AgibotA3UltraP1.Data());
end CoupledContact;

model RiserTouch "P1 toe overlaps the first riser by 1 mm, with both feet clear of the floor"
  extends RumPakStd.Worlds.MovingCompany.AgibotHandling(
    rig=AgibotA3UltraP1.Data(),robot(useCoupledContact=false),
    startPose=approachPose(rig,{-0.26443,0},0.01));
initial equation
  assert(abs(robot.contactGap[1]+.001)<1e-6 and robot.contactNormal[1,1]<-.999,
    "The leading toe must push into the vertical face of the first step");
end RiserTouch;

model RiserClear "The same P1 pose, shifted back 2 mm"
  extends RumPakStd.Worlds.MovingCompany.AgibotHandling(
    rig=AgibotA3UltraP1.Data(),robot(useCoupledContact=false),
    startPose=approachPose(rig,{-0.26643,0},0.01));
initial equation
  assert(abs(robot.contactGap[1]-.001)<1e-6 and robot.contactNormal[1,1]<-.999,
    "The leading toe must see the nearby riser before contact");
end RiserClear;
