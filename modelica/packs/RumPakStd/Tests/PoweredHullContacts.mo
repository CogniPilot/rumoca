// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
model PoweredHullContacts "Powerboats approach a 40 cm dock beam in still water under sustained thrust"
  import Rumoca.LieGroups.SO3.Quat;
  import Rumoca.Marine.Sailing.Shore;
  parameter Real gap(unit="m")=.42 "Distance from each bow to the near face of its dock";
  constant Real hull[96,3]=Shore.cruiserVertices(),skiff[42,3]=Shore.committeeVertices();
  RumPakStd.Entities.SeaRaySundancer320.Cruise cruiser(throttleLever=1,
    world(floorHeight=-20,waterHeight=0,nObstacles=1,obstacles=[hull[90,1]+gap+.2,0,0,.2,5,3,0]));
  RumPakStd.Entities.BostonWhaler190.Cruise launch(throttleLever=1,
    world(floorHeight=-20,waterHeight=0,nObstacles=1,obstacles=[skiff[36,1]+gap+.2,0,0,.2,5,3,0]));
  output Real travel[2](each unit="m") "Advance of the foremost point, including pitch and yaw";
protected
  Real a[3,3]=Quat.to_DCM(cruiser.system.rendered.pose.q);
  Real b[3,3]=Quat.to_DCM(launch.system.rendered.pose.q);
equation
  travel[1]=cruiser.system.sites[1,1]+max(hull*a[1,:])-hull[90,1];
  travel[2]=launch.system.sites[1,1]+max(skiff*b[1,:])-skiff[36,1];
  assert(max(travel)<gap+.2,"A powered bow passed the centre of the dock beam");
  when terminal() then
    assert(min(travel)>gap-.08 and min(cruiser.rpm,launch.rpm)>1000,
      "Both boats must reach the dock under power");
    assert(max(cruiser.speed,launch.speed)<.2,"Both hulls must settle against the dock");
  end when;
  annotation(__rumoca(Solver(FixedStep=.02)),experiment(StopTime=6,Interval=.02,Solver="fixed-step"));
end PoweredHullContacts;
