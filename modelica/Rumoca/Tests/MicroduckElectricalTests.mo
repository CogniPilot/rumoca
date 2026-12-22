within Rumoca.Tests;
model MicroduckElectricalTests "Rigid-jaw MicroDuck standing for 0.5 s with servo torque following the pack voltage"
  // Pinned from a run of this model. The proportional servo it replaced ended with the knee at 0.159 rad
  // and its torque at -0.090 N.m, both well outside these tolerances.
  Entities.Humanoid.Microduck.JawLocked robot;
equation
  assert(time < 0.5 - 1e-9 or abs(robot.jointPosition[4] - 0.13265) < 2e-3, "left knee angle after 0.5 s standing");
  assert(time < 0.5 - 1e-9 or abs(robot.motorTorque[4] + 0.10387) < 2e-3, "left knee servo torque after 0.5 s standing");
  assert(time < 0.5 - 1e-9 or abs(robot.terminalVoltage - 7.39848) < 1e-3, "pack voltage under the standing load");
  assert(time < 0.5 - 1e-9 or abs(robot.bodyPosition[1,3] - 0.11757) < 1e-3, "trunk height after 0.5 s standing");
end MicroduckElectricalTests;
