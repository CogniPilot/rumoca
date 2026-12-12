within Rumoca.Systems.Powerboat.SeaRaySundancer320;
model System "World-coupled SeaRaySundancer320"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=15);
  Real water[nSites,3] "Water velocity at each site [m/s]";
  Real surface[nSites] "Free-surface height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Plant plant(meanSeaLevel=surface[1],waterVelocityENU=water[1,:],
    sectionWaterElevation={{surface[1+(h-1)*6+j]-surface[1] for j in 1:6} for h in 1:2},
    driveWaterElevation=surface[14:15]-fill(surface[1],2));
equation
  for i in 1:nSites loop
    water[i,:]=world.water(sites[i,:],time,world.data);
    surface[i]=world.surface(sites[i,:],time,world.data);
  end for;
  sites[1,:]=plant.boatPose[1:3];
  // The cruiser's rotation takes forward, left and up into ENU (heading, then pitch and roll).
  rendered.pose.r=plant.boatPose[1:3];
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(plant.rotationBodyToENU);
  rendered.nLinks=0;
  for h in 1:2 loop
    for j in 1:6 loop
      sites[1+(h-1)*6+j,:]=plant.sectionPointsENU[h,j,:];
    end for;
  end for;
  sites[14:15,:]=plant.drivePointsENU;
end System;
