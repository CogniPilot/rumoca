within RumPakStd.Entities.BostonWhaler190;
model System "World-coupled BostonWhaler190"
  extends Rumoca.Simulation.Robotics.WaterSystem(final nSites=6);
  Plant plant(initialEast=spawn.positionENU[1],initialNorth=spawn.positionENU[2],
    initialHeading=spawn.yawENU,initialZ=spawn.positionENU[3]+.2,
    waterVelocityENU=water[1,:],stationSeaElevation=surface[2:5],propellerSeaElevation=surface[6],
    externalWrench=zeros(6),throttleLever=0,helmLever=0,bilgePump=0);
equation
  sites[1,:]=plant.boatPose[1:3];
  for k in 1:4 loop
    sites[k+1,:]={plant.stationSamplePointsENU[k,1],plant.stationSamplePointsENU[k,2],plant.boatPose[3]};
  end for;
  sites[6,:]=plant.propellerPositionENU;
  // The plant's rotation already takes forward, port and up into ENU, the Pose frame.
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(plant.rotationBodyToENU);
end System;
