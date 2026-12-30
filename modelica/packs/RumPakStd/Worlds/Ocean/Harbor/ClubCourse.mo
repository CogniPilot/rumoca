// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
model ClubCourse "Three floating marks and the committee launch at its harbor berth"
  outer Rumoca.Simulation.Robotics.EarthWorld world;
  extends RumPakStd.Entities.MarkField(
    final buoyCapacity=3,final rollingStarts=false,
    gateEast=committeeStation[1]+committeeMastX*cos(committeeYaw)-rightE*lineLength/2,
    gateNorth=committeeStation[2]+committeeMastX*sin(committeeYaw)-rightN*lineLength/2,
    mooringWind=world.weatherWind[1:2],mooringCurrent=flowENU[1:2]);
protected
  Real flowENU[3]=world.water(committeeStation,time,world.data);
equation
  deckState=cat(1,committeeStation,{committeeYaw},zeros(8));
  mooringPoint[4,:]=committeeStation+{bowLead*cos(committeeYaw),bowLead*sin(committeeYaw),bowHeight};
  leadVelocity[4,:]=zeros(3);
  fairlead[4,:]=mooringPoint[4,:];
  when sample(0,.1) then
    buoyWater={world.surfaceSamples({{localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j],0}
      for j in 1:3},time,world.data) for b in 1:buoyCapacity};
    lastBuoyWater=if initial() then buoyWater else pre(buoyWater);
    stamp=time;
  end when;
end ClubCourse;
