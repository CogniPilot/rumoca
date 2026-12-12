within Rumoca.Systems.Powerboat.BostonWhaler190;
model System "World-coupled BostonWhaler190"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=6);
  Real water[nSites,3] "Water velocity at each site [m/s]";
  Real surface[nSites] "Free-surface height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Plant plant(waterVelocityENU=water[1,:],stationSeaElevation=surface[2:5],propellerSeaElevation=surface[6],
    externalWrench=zeros(6),throttleLever=0,helmLever=0,bilgePump=0);
equation
  for i in 1:nSites loop
    water[i,:]=world.water(sites[i,:],time,world.data);
    surface[i]=world.surface(sites[i,:],time,world.data);
  end for;
  sites[1,:]=plant.boatPose[1:3];
  for k in 1:4 loop
    sites[k+1,:]={plant.stationSamplePointsENU[k,1],plant.stationSamplePointsENU[k,2],plant.boatPose[3]};
  end for;
  sites[6,:]=plant.propellerPositionENU;
  // The plant's rotation already takes forward, port and up into ENU, the Pose frame.
  rendered.pose.r=plant.boatPose[1:3];
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(plant.rotationBodyToENU);
  rendered.nLinks=0;
end System;
