within Rumoca.Simulation.Systems;
model Altimetry "Height above the world's terrain for every Sensed altimeter"
  parameter Integer nSensors(min=0)=0;
  Robotics.SensedSlot sensors[nSensors](each nTruth=1) "truth[1]: height above terrain [m]";
  outer Robotics.EarthWorld world;
  Collision.TerrainQuery groundQuery(final nSites=nSensors,
    sites={sensors[i].pose.r for i in 1:nSensors}) if nSensors>0;
equation
  for i in 1:nSensors loop
    sensors[i].truth[1] = sensors[i].pose.r[3] - groundQuery.height[i];
  end for;
  annotation(Documentation(info="<html>
<h4>What the sensor measures</h4>
<p>Connect each altimeter to a <a href=\"modelica://Rumoca.Simulation.Robotics.SensedPort\">Sensed port</a> with one truth value. The system samples the world terrain at the sensor position and subtracts that height from the sensor’s up coordinate.</p>
<p>Read <code>truth[1]</code> in metres. This is vertical clearance above terrain. A tilted sensor still reports vertical clearance, and a sensor below the terrain reports a negative value.</p>
</html>"));
end Altimetry;
