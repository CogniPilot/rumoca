within RumPakStd.Entities.LivoxMid360;
model System "Stationary Livox MID-360"
  extends Rumoca.Simulation.Robotics.FixedMount(redeclare model Device = Plant);
  RumPakStd.Systems.RangeReturns returns(nRays=device.nRays,directions=device.directions);
equation
  connect(device.sensed,returns.sensor);
end System;
