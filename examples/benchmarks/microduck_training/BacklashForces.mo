// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Modelica adaptation of MuJoCo Warp 3.8.1 passive.py, smooth.py (rne),
// forward.py (actuation, smooth force) and support.py (_apply_ft).
// Copyright 2025 The Newton Developers.
// Pollen Robotics microduck_rl 2f1f76bc6abb4df32ebf46510215b3d2c497c2b9,
// Mjlab-Velocity2-Rough-Backlash-MicroDuck, after BAM writes the motor controls.
within;
model BacklashForces "Velocity2 smooth generalized forces before the mass solve"
  import Rigid = Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;
  import Geometry = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function dampingPair "No spring, fluid or gravity compensation in this deployment"
    input Real rate, damping;
    output Real forces[2] "Joint spring and damper, excluding constraint friction";
  protected
    Real viscous[1];
  algorithm
    viscous := Rigid.linearDamping({rate},{damping});
    forces := {0.0,viscous[1]};
  end dampingPair;

  function worldAcceleration
    input Real gravity[3];
    output Real acceleration[6];
  algorithm
    acceleration := {0.0,0.0,0.0,-gravity[1],-gravity[2],-gravity[3]};
  end worldAcceleration;

  function biasWrench "RNE forward pass without joint acceleration or external loads"
    input Real inertia[10], velocity[6], acceleration[6];
    output Real wrench[6];
  algorithm
    wrench := Rigid.bodyWrench(inertia,velocity,acceleration,zeros(6),false);
  end biasWrench;

  function motorForce "Fixed gain, no actuator bias, command and force limits in that order"
    input Real control, controlRange[2], gain, forceRange[2];
    output Real force;
  protected
    Real clipped;
  algorithm
    clipped := max(controlRange[1],min(controlRange[2],control));
    force := max(forceRange[1],min(forceRange[2],gain*clipped+0.0));
  end motorForce;

  function transmitted "The paired backlash hinge has no actuator of its own"
    input Real moment, force;
    output Real effort;
  algorithm
    effort := moment*force;
  end transmitted;

  function combine
    input Real passive, bias, motor, applied;
    output Real result;
  protected
    Real generalized[1];
  algorithm
    generalized := Rigid.smoothForce({passive},{bias},{motor},{applied});
    result := generalized[1];
  end combine;

  function bodyLoad "One descendant in the external force and torque projection"
    input Real axis[6], point[3], center[3], load[6];
    output Real contribution;
  protected
    Real jacobian[6], crossTerm[3], moment;
  algorithm
    jacobian[1:3] := axis[4:6];
    jacobian[4:6] := axis[1:3];
    crossTerm := Geometry.crossProduct(axis[1:3],point-center);
    moment := 0;
    for k in 1:3 loop
      moment := fusedMultiplyAdd(crossTerm[k],load[k],moment);
    end for;
    contribution := Rigid.spatialDot(jacobian,load)+moment;
  end bodyLoad;

  function accumulate
    input Real prior, increment;
    output Real total;
  algorithm
    total := prior+increment;
  end accumulate;

  input Real rate = 0, damping = 0, gravity[3] = {0,0,-9.81};
  input Real derivative[6] = zeros(6), inertia[10] = zeros(10), velocity[6] = zeros(6);
  input Real axis[6] = zeros(6), composite[6] = zeros(6);
  input Real control = 0, controlRange[2] = {-1,1}, gain = 1, forceRange[2] = {-1,1};
  input Real gear = 1, applied = 0, point[3] = zeros(3), center[3] = zeros(3), load[6] = zeros(6);
  output Real components[2] = dampingPair(rate,damping);
  output Real passive = accumulate(components[1],components[2]);
  output Real world[6] = worldAcceleration(gravity);
  output Real acceleration[6] = Rigid.addVelocity(world,derivative,rate);
  output Real wrench[6] = biasWrench(inertia,velocity,acceleration);
  output Real bias = Rigid.spatialDot(axis,composite);
  output Real rotor = motorForce(control,controlRange,gain,forceRange);
  output Real motor = transmitted(gear,rotor);
  output Real smooth = combine(passive,bias,motor,applied);
  output Real bodyForce = bodyLoad(axis,point,center,load);
end BacklashForces;
