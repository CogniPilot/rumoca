within RumPakStd.Entities.Microduck;
model System "World-coupled Microduck"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  Real terrain[nSites]={world.terrain(sites[i,:],time,worldData) for i in 1:nSites} "Terrain height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body(rendered(maxLinks=15));
  Real windENU[3]=world.air(sites[1,:],time,worldData);
  Real airEffort[6]=airLoad(windENU,plant.trunk.v_0,plant.bodyRotation[1,:,:],plant.trunk.frame_a.R.w);
  Stand plant(initialSite=spawn.positionENU,initialYaw=spawn.yawENU,
    floorElevation=terrain[1],trunkContact(
    additionalForce=airEffort[1:3],additionalMoment=plant.bodyRotation[1,:,:]*airEffort[4:6]));
equation
  sites[1,:]=plant.bodyPosition[1,:];
  // The robot's world is z-up with x and y horizontal, the ENU the System already samples
  // fields in. The root pose is the trunk (body 1); every body is a link-pose row, in the
  // viewer's link order, from its world-from-body rotation.
  rendered.pose.r=plant.bodyPosition[1,:];
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(plant.bodyRotation[1,:,:]);
  rendered.nLinks=15;
  for i in 1:15 loop
    rendered.linkPose[i,:]=cat(1,plant.bodyPosition[i,:],Rumoca.LieGroups.SO3.Quat.from_DCM(plant.bodyRotation[i,:,:]));
  end for;
end System;
