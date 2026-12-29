within RumPakStd.Entities.Microduck;
model System "World-coupled Microduck"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  extends Rumoca.Simulation.Robotics.Body(rendered(maxLinks=15));
  input Real head[5](each min=-1,each max=1)={0,0,0,0,-1}
    "Neck pitch, head pitch, yaw, roll and jaw servo commands";
  output Real angle[5](each unit="rad")=plant.jointPosition[6:10];
  output Real motion(unit="rad/s")=sqrt(sum(plant.jointVelocity[6:10].^2));
  output Real charge=plant.stateOfCharge;
protected
  Rumoca.Simulation.Systems.Collision.TerrainQuery groundQuery(
    final nSites=nSites,sites=sites);
  Real terrain[nSites]=groundQuery.height "Terrain height at each site [m]";
  Real windENU[3]=world.air(sites[1,:],time,world.data);
  Real airEffort[6]=airLoad(windENU,plant.trunk.v_0,plant.bodyRotation[1,:,:],plant.trunk.frame_a.R.w);
  Stand plant(initialSite=spawn.positionENU,initialYaw=spawn.yawENU,
    action=cat(1,zeros(5),head,zeros(5)),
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
  rendered.linkPose=Rumoca.Simulation.Systems.Render.framePoses(plant.bodyPosition,plant.bodyRotation);
end System;
