within Rumoca.Systems.Humanoid.Microduck;
model System "World-coupled Microduck"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  extends Rumoca.Simulation.Interfaces.Entity(rendered(maxLinks=15));
  Robot plant(floorElevation=terrain[1]);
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
