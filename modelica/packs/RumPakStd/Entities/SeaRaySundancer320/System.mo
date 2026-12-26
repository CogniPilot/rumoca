within RumPakStd.Entities.SeaRaySundancer320;
model System "World-coupled SeaRaySundancer320"
  extends Rumoca.Simulation.Robotics.WaterSystem(final nSites=15);
  Plant plant(initialEast=spawn.positionENU[1],initialNorth=spawn.positionENU[2],
    initialHeading=spawn.yawENU,
    meanSeaLevel=surface[1],waterVelocityENU=water[1,:],
    sectionWaterElevation={{surface[1+(h-1)*6+j]-surface[1] for j in 1:6} for h in 1:2},
    driveWaterElevation=surface[14:15]-fill(surface[1],2));
equation
  sites[1,:]=plant.boatPose[1:3];
  // The cruiser's rotation takes forward, left and up into ENU (heading, then pitch and roll).
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(plant.rotationBodyToENU);
  for h in 1:2 loop
    for j in 1:6 loop
      sites[1+(h-1)*6+j,:]=plant.sectionPointsENU[h,j,:];
    end for;
  end for;
  sites[14:15,:]=plant.drivePointsENU;
end System;
