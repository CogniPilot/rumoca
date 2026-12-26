within RumPakStd.Entities.Cubs2;
model System "World-coupled Cubs2"
  extends Rumoca.Simulation.Robotics.AirTerrainSystem(final nSites=1);
  input Real aileron(min=-1,max=1)=0;
  input Real elevator(min=-1,max=1)=0;
  input Real rudder(min=-1,max=1)=0;
  input Real throttle(min=0,max=1)=0;
  Plant plant(launchSite=spawn.positionENU,q_start=spawn.orientation,
    windENU=air[1,:],floorElevation=terrain[1],
    ail=aileron,elev=elevator,rud=rudder,thr=throttle);
equation
  sites[1,:]=plant.position;
  // RigidBody6DOF's quaternion is already the Pose convention (scalar first, body FLU to ENU).
  // Its norm is held only by a soft renormalization gain, so it drifts past the Entity's 1e-9
  // during a hard ground impact; the rendered pose is its normalized value.
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(plant.quat);
end System;
