// SPDX-License-Identifier: Apache-2.0
// Equations adapted from MuJoCo Warp 4.1.0, smooth.py and forward.py.
// Copyright 2025 The Newton Developers.
model Agibot089Actuation "Hinge motors and smooth force for SONIC 089"
  import RigidBody = Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;

  function product
    input Real coefficient, value;
    output Real result;
  algorithm
    result := coefficient*value;
  end product;

  function jointForce
    input Real actuator, gravity, bounds[2];
    input Boolean compensate, limited;
    output Real clipped;
  protected
    Real force;
  algorithm
    force := if compensate then actuator + gravity else actuator;
    clipped := if limited then min(max(force, bounds[1]), bounds[2]) else force;
  end jointForce;

  function smoothForce
    input Real passive, bias, actuator, applied;
    output Real force;
  protected
    Real result[1];
  algorithm
    result := RigidBody.smoothForce({passive}, {bias}, {actuator}, {applied});
    force := result[1];
  end smoothForce;

  input Real gear = 1, position = 0, velocity = 0, gain = 1, control = 0, partialVelocity = 0;
  input Real actuator = 0, gravity = 0, bounds[2] = {-320, 320};
  input Boolean compensate = false, limited = true;
  input Real passive = 0, bias = 0, applied = 0;
  output Real length = product(gear, position);
  output Real projectedVelocity = Rumoca.MathUtilities.fusedMultiplyAdd(gear, velocity, partialVelocity);
  output Real motorForce = Rumoca.MathUtilities.fusedMultiplyAdd(gain, control, 0);
  output Real generalizedForce = product(gear, motorForce);
  output Real limitedForce = jointForce(actuator, gravity, bounds, compensate, limited);
  output Real total = smoothForce(passive, bias, limitedForce, applied);
end Agibot089Actuation;
