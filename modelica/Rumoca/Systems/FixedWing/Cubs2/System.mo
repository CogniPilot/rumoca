within Rumoca.Systems.FixedWing.Cubs2;
model System "World-coupled Cubs2"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  Real air[nSites,3] "Air velocity at each site [m/s]";
  Real terrain[nSites] "Terrain height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Plant plant(windENU=air[1,:],floorElevation=terrain[1],ail=0,elev=0,rud=0,thr=0);
equation
  for i in 1:nSites loop
    air[i,:]=world.air(sites[i,:],time,world.data);
    terrain[i]=world.terrain(sites[i,:],time,world.data);
  end for;
  sites[1,:]=plant.position;
  // RigidBody6DOF's quaternion is already the Pose convention (scalar first, body FLU to ENU).
  // Its norm is held only by a soft renormalization gain, so it drifts past the Entity's 1e-9
  // during a hard ground impact; the rendered pose is its normalized value.
  rendered.pose.r=plant.position;
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(plant.quat);
  rendered.nLinks=0;
end System;
