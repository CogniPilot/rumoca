// SPDX-License-Identifier: Apache-2.0
// Arithmetic adapted from MuJoCo Warp 4.1.0, smooth.py, passive.py and math.py.
// Copyright 2025 The Newton Developers.
model Agibot089BodyForces "Spatial velocity, Newton-Euler and passive operations for SONIC 089"
  import Body = Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;
  import Geometry = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function worldAcceleration
    input Real gravity[3];
    output Real acceleration[6];
  algorithm
    acceleration := cat(1, zeros(3), -gravity);
  end worldAcceleration;

  function axisDerivative
    input Real velocity[6], axis[6];
    input Boolean rotating;
    output Real derivative[6];
  algorithm
    derivative := if rotating then Body.motionCross(velocity, axis) else zeros(6);
  end axisDerivative;

  function accumulateWrench
    input Real wrenches[2, 6];
    output Real wrench[6];
  algorithm
    wrench := wrenches[1, :] + wrenches[2, :];
  end accumulateWrench;

  function jointDamper
    input Real speed, damping, polynomial[2];
    input Boolean enabled;
    output Real force;
  protected
    Real rate;
    Real coefficient;
  algorithm
    rate := abs(speed);
    coefficient := fusedMultiplyAdd(polynomial[2]*rate, rate, fusedMultiplyAdd(polynomial[1], rate, damping));
    // Warp's scalar negation subtracts from zero, including at signed zero velocity.
    force := if enabled and (damping <> 0 or polynomial[1] <> 0 or polynomial[2] <> 0)
      then (0 - speed)*coefficient else 0;
  end jointDamper;

  function gravityContribution
    input Real axis[6], point[3], origin[3], gravity[3], mass, compensation;
    input Boolean ancestor;
    output Real force;
  protected
    Real jacobian[3];
    Real applied[3];
  algorithm
    jacobian := if ancestor then axis[4:6] + Geometry.crossProduct(axis[1:3], point - origin) else zeros(3);
    applied := ((-gravity)*mass)*compensation;
    force := fusedMultiplyAdd(jacobian[3], applied[3],
      fusedMultiplyAdd(jacobian[1], applied[1], jacobian[2]*applied[2]));
  end gravityContribution;

  function passiveForce
    input Real spring, damper, gravityCompensation;
    input Boolean compensationEnabled;
    output Real force;
  algorithm
    force := spring + damper;
    if compensationEnabled then
      force := force + gravityCompensation;
    end if;
  end passiveForce;

  input Real first[6] = zeros(6), second[6] = zeros(6), applied[6] = zeros(6);
  input Real inertia[10] = zeros(10), rate = 0;
  input Boolean flag = false;
  input Real point[3] = zeros(3), origin[3] = zeros(3), gravity[3] = {0, 0, -9.81};
  input Real spring = 0, damping = 0, polynomial[2] = zeros(2), mass = 1, compensation = 0;
  output Real rootAcceleration[6] = worldAcceleration(gravity);
  output Real accumulatedMotion[6] = Body.addVelocity(first, second, rate);
  output Real derivative[6] = axisDerivative(first, second, flag);
  output Real rigidWrench[6] = Body.bodyWrench(inertia, first, second, applied, flag);
  output Real combinedWrench[6] = accumulateWrench({first, second});
  output Real projectedForce = Body.spatialDot(first, second);
  output Real damper = jointDamper(rate, damping, polynomial, flag);
  output Real gravityForce = gravityContribution(first, point, origin, gravity, mass, compensation, flag);
  output Real passive = passiveForce(spring, damper, gravityForce, flag);
end Agibot089BodyForces;
