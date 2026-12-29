within RumPakStd.Entities.Cubs2;
model System "Sport Cub sampling wind, terrain and other ECS bodies"
  extends Exterior(final nSites=1+Rig.probeCount,body=cat(1,
    plant.position+plant.R*((Rig.minCorner+Rig.maxCorner)/2),
    abs(plant.R)*((Rig.maxCorner-Rig.minCorner)/2),{0,bodyId}));
  input Real aileron(min=-1,max=1)=0;
  input Real elevator(min=-1,max=1)=0;
  input Real rudder(min=-1,max=1)=0;
  input Real throttle(min=0,max=1)=0;
  output Real airspeed(unit="m/s")=plant.airspeed;
  output Real height(unit="m")=plant.position[3]-terrain[1];
protected
  Plant plant(launchSite=spawn.positionENU,q_start=spawn.orientation,
    final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    boxVelocity=cat(1,world.collision.solidVelocities,zeros(nObstacles+nBodies-world.collision.nSolids,3)),
    windENU=air[1,:],ground=terrain[2:nSites],
    ail=aileron,elev=elevator,rud=rudder,thr=throttle);
equation
  sites[1,:]=plant.position;
  sites[2:nSites,:]=plant.probePosition;
  ailAngle=plant.ail_rad;
  elevAngle=plant.elev_rad;
  rudAngle=plant.rud_rad;
  // The thrust-only motor has no shaft state. Estimate propeller speed
  // from thrust fraction for animation and the visual tachometer.
  propellerSpeed=820*sqrt(plant.thr_out);
  rollSpeed=plant.wheelSpeed;
  rendered.pose.q=plant.quat;
end System;
