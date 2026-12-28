// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
model SensorSuite "Ideal encoders, inertial sensors and optical mounts"
  extends Rumoca.Simulation.Robotics.TreeSensors(redeclare record RigData = Geometry);
end SensorSuite;
