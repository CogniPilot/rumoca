within RumPakStd.Entities.BostonWhaler190;
model Moored "Unpowered launch with a relocatable course origin"
  extends Rumoca.Simulation.Robotics.Body;
  input Real origin[2],water[4],current[2];
  parameter Real heading=0;
  Rumoca.Simulation.Robotics.ShellPort shell;
  output Real attitude[4]={plant.boatPose[3],plant.boatPose[6],plant.boatPose[4],-plant.boatPose[5]} "Elevation, yaw, roll and nose-up pitch";
  output Real stationOffsets[4,2]=plant.stationSamplePointsENU[:,1:2];
protected
  Plant plant(initialZ=-.01,flotationDatum=.21,initialHeading=heading,
    throttleLever=0,helmLever=0,bilgePump=0,waterVelocityENU={current[1],current[2],0},
    stationSeaElevation=water,propellerSeaElevation=water[3],externalWrench=shell.wrench);
equation
  rendered.pose.r=plant.boatPose[1:3]+{origin[1],origin[2],0};
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(attitude[2],attitude[4],attitude[3]);
  rendered.nLinks=0;
  shell.position=rendered.pose.r;
  shell.rotation=plant.rotationBodyToENU;
  shell.velocity=plant.velocityENU;
  shell.spin=plant.angularVelocityENU;
  annotation(Documentation(info="<html>
<p>Supply four water elevations and two horizontal current components. The origin translates
the displayed boat position. The attitude vector reports elevation, yaw, roll and nose-up
pitch in that order. Throttle and helm are held at zero.</p>
</html>"));
end Moored;
