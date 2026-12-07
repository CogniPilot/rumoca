// SPDX-License-Identifier: Apache-2.0
model ArticulatedStepProbe
  "Five millisecond semi-implicit step on the recorded MicroDuck arena layout"
  extends ArticulatedContactProbe;
  import Integration = Rumoca.MultiBodyLie.Integration;

  constant Integer positions = 28;
  constant Real step(unit = "s") = 0.005;
  input Real position[positions] = cat(1, {0, 0, 0, 1}, zeros(20), {1, 0, 0, 0});
  input Real velocity[dofs] = zeros(dofs);
  input Real damping[dofs] = zeros(dofs);
  output Real positionNext[positions];
  output Real velocityNext[dofs];
equation
  velocityNext = Integration.dampedVelocity(mass, velocity, mass * acceleration, damping, step);
  // Robot free joint, 14 hinges, then the ball's free joint.
  positionNext[1:3] = position[1:3] + step * velocityNext[1:3];
  positionNext[4:7] = Integration.bodyAngularStep(position[4:7], velocityNext[4:6], step);
  positionNext[8:24] = position[8:24] + step * velocityNext[7:23];
  positionNext[25:28] = Integration.bodyAngularStep(position[25:28], velocityNext[24:26], step);
end ArticulatedStepProbe;
