within Rumoca.Simulation.Systems;
model Altimetry "Height above the world's terrain for every Sensed altimeter"
  parameter Integer nSensors(min=0)=0;
  Robotics.SensedSlot sensors[nSensors](each nTruth=1) "truth[1]: height above terrain [m]";
  outer Robotics.EarthWorld world;
equation
  for i in 1:nSensors loop
    sensors[i].truth[1] = sensors[i].pose.r[3] - world.terrain(sensors[i].pose.r, time, world.data);
  end for;
end Altimetry;
