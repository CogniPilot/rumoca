within RumPakStd.Entities.LivoxMid360;
model System "Stationary Livox MID-360"
  extends Rumoca.Simulation.Robotics.FixedMount(redeclare model Device = Plant);
  output Real ranges[device.nRays](each unit="m")=device.ranges;
  output Real stamp(unit="s")=returns.stamp;
  output Real scanPose[7]=returns.scanPose;
protected
  RumPakStd.Systems.RangeReturns returns(nRays=device.nRays,directions=device.directions);
equation
  connect(device.sensed,returns.sensor);
end System;
