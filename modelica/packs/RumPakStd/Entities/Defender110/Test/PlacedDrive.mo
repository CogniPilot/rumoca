// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Defender110.Test;
model PlacedDrive "A nonzero spawn seeds the collision body and rendered chassis together"
  extends RumPakStd.Entities.Defender110.Drive(
    positionENU={-60,23,183.5},heading=Modelica.Constants.pi/2,
    world(floorHeight=183.5),drive=1);
equation
  // The body published to other vehicles describes the start of the step.
  // The chassis already includes motion from the accelerator command.
  assert(time>=system.stepTime or max(abs(body[1:2]-positionENU[1:2]))<1e-9,
    "The first collision body starts at the selected east and north coordinates");
  assert(time>=system.stepTime or
    (abs(chassisENU[3]-positionENU[3])<0.001 and abs(attitude[1]-heading)<1e-9),
    "The chassis starts at the selected altitude and heading");
  assert(max(abs(render.pose[1,1:3]-chassisENU))<1e-9,
    "The render slot follows the chassis throughout the launch");
  assert(abs(chassisENU[2]-positionENU[2])<1e-9 and chassisENU[1]>body[1],
    "The chassis advances due east from the collision body");
  when sample(system.stepTime,system.stepTime) then
    assert(abs(body[1]-pre(chassisENU[1]))<1e-9,
      "Each subsequent step begins at the preceding chassis position");
  end when;
  annotation(experiment(StopTime=0.08));
end PlacedDrive;
