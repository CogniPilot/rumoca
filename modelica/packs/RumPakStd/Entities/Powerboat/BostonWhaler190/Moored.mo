within RumPakStd.Entities.Powerboat.BostonWhaler190;
model Moored "Unpowered launch with a relocatable course origin"
  extends Rumoca.Simulation.Robotics.Body;
  input Real origin[2],water[4],current[2];
  parameter Real heading=0;
  Rumoca.Simulation.Robotics.ShellPort shell;
  Plant plant(initialZ=-.01,flotationDatum=.21,initialHeading=heading,
    throttleLever=0,helmLever=0,bilgePump=0,waterVelocityENU={current[1],current[2],0},
    stationSeaElevation=water,propellerSeaElevation=water[3],externalWrench=shell.wrench);
equation
  rendered.pose.r=plant.boatPose[1:3]+{origin[1],origin[2],0};
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.yaw,-plant.pitch,plant.roll);
  rendered.nLinks=0;
  shell.position=rendered.pose.r;
  shell.rotation=plant.rotationBodyToENU;
  shell.velocity=plant.velocityENU;
  shell.spin=plant.angularVelocityENU;
end Moored;
