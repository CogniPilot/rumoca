// SPDX-License-Identifier: Apache-2.0
model MicroDuckOceanLoadsProbe "Check Ocean MicroDuck telemetry and applied generalized loads"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  import Loads = RumPakStd.Worlds.Outdoor.Ocean.MicroDuckLoads;
  parameter A.Geometry rig = A.geometry();
  input Real position[A.positions] = cat(1,{0,0,0.11812345278128612,1,0,0,0},A.home);
  input Real velocity[A.dofs] = zeros(A.dofs);
  input Real gripActive=0, gripTarget[3]=zeros(3), gripVelocity[3]=zeros(3);
  input Real waterHeight=-1000, waterVelocity[3]=zeros(3);
  output Real effort[A.dofs];
  output Real stepEffort[A.dofs];
  output Real gripForce[3];
  output Real gripUtilization;
  output Real beakVelocity[3];
  output Real gripCapacity;
  output Real beakPosition[3];
  output Real waterForce[3];
  output Real waterTorque[3];
  output Real immersedFraction;
protected
  Real bodyPosition[A.bodies,3];
  Real bodyRotation[A.bodies,3,3];
  Real jointAxis[A.hinges,3];
equation
  (bodyPosition,bodyRotation,jointAxis) = A.pose(rig,position);
  (effort,gripForce,gripUtilization,beakVelocity,gripCapacity,beakPosition,waterForce,waterTorque,immersedFraction) =
    Loads.evaluate(rig.jawLength,bodyPosition,bodyRotation,jointAxis,velocity,gripActive,gripTarget,gripVelocity,
      waterHeight,waterVelocity);
  stepEffort = Loads.evaluate(rig.jawLength,bodyPosition,bodyRotation,jointAxis,velocity,gripActive,gripTarget,
    gripVelocity,waterHeight,waterVelocity,false);
end MicroDuckOceanLoadsProbe;
