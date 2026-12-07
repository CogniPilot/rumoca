// SPDX-License-Identifier: Apache-2.0
within Rumoca.Worlds.Ocean;
package MicroDuckLoads "Ocean water and rope loads on the articulated MicroDuck"
  import A = Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics;
  import Contact = Rumoca.Collision.PyramidalContact;

  function evaluate "Evaluate the Ocean MicroDuck water and rope coupling in plant ENU"
    input Real jawLength(unit="m") "Calibrated jaw length";
    input Real bodyPosition[A.bodies,3];
    input Real bodyRotation[A.bodies,3,3] "Body to world";
    input Real jointAxis[A.hinges,3] "Hinge axes in world coordinates";
    input Real velocity[A.dofs] "World trunk velocity, trunk-local angular velocity, then hinge rates";
    input Real gripActive=0 "Rope load is enabled above 0.5";
    input Real gripTarget[3](each unit="m")=zeros(3);
    input Real gripVelocity[3](each unit="m/s")=zeros(3);
    input Real waterHeight(unit="m")=-1000 "Free surface in plant coordinates";
    input Real waterVelocity[3](each unit="m/s")=zeros(3) "Local current in plant coordinates";
    input Boolean observeGrip=true "Also evaluate beak telemetry while the rope is inactive";
    output Real effort[A.dofs] "World force, trunk-local torque, then hinge torques";
    output Real gripForce[3](each unit="N") "Rope force applied to the upper beak in world axes";
    output Real gripUtilization "Demand divided by the estimated grip capacity";
    output Real beakVelocity[3](each unit="m/s") "Grasp point velocity for the rope controller";
    output Real gripCapacity(unit="N") "Two-pad grip capacity used by the rope controller";
    output Real beakPosition[3](each unit="m") "Point of application of the rope load";
    output Real waterForce[3](each unit="N") "Water force at the trunk origin in world axes";
    output Real waterTorque[3](each unit="N.m") "Water drag couple at the trunk origin in world axes";
    output Real immersedFraction "Estimated flooded-chassis immersion";
  protected
    Real relativeVelocity[3];
    Real angularVelocity[3];
    Real linearJacobian[3,A.dofs];
    Real demand[3];
    Real loadMagnitude;
    Real seating;
  algorithm
    effort := zeros(A.dofs);
    gripForce := zeros(3);
    gripUtilization := 0;
    gripCapacity := 0;
    beakVelocity := zeros(3);
    beakPosition := zeros(3);
    waterForce := zeros(3);
    waterTorque := zeros(3);

    // Preserve the estimated displacement and drag of the flooded, open chassis.
    immersedFraction := min(1, max(0, (waterHeight - bodyPosition[1,3] + 0.09) / 0.18));
    if immersedFraction > 0 then
      relativeVelocity := velocity[1:3] - waterVelocity;
      angularVelocity := bodyRotation[1,:,:] * velocity[4:6];
      waterForce := immersedFraction * ({0,0,1025 * 9.80665 * 0.00048}
        - 7.2 * sqrt(relativeVelocity * relativeVelocity) * relativeVelocity);
      waterTorque := -immersedFraction * 0.006 * sqrt(angularVelocity * angularVelocity) * angularVelocity;
      effort[1:3] := waterForce;
      effort[4:6] := transpose(bodyRotation[1,:,:]) * waterTorque;
    end if;

    if gripActive > 0.5 or observeGrip then
      beakPosition := bodyPosition[A.headBody,:] + bodyRotation[A.headBody,:,:] * A.beakInHead;
      (linearJacobian,) := Contact.pointJacobians(A.headBody, A.dofs, A.parent,
        A.firstDof, A.dofCount, A.bodyJoint, bodyPosition, bodyRotation,
        bodyPosition[2:A.bodies,:], jointAxis, beakPosition);
      beakVelocity := linearJacobian * velocity;
      demand := 210 * (gripTarget - beakPosition) + 5 * (gripVelocity - beakVelocity);
      loadMagnitude := sqrt(demand * demand);
      // An inward load seats the bar in the throat. An outward load relies on pad friction.
      seating := max(0, -demand * (bodyRotation[A.headBody,:,:] * {0,0,-1}) / max(0.001, loadMagnitude));
      gripCapacity := 0.346 * 1.0 / jawLength * (1.1 + 0.7 * seating);
      if gripActive > 0.5 then
        gripUtilization := loadMagnitude / gripCapacity;
        gripForce := demand * min(1, gripCapacity / max(0.01, loadMagnitude));
        effort := effort + transpose(linearJacobian) * gripForce;
      end if;
    end if;
    annotation(Documentation(info="<html><p>These are the Ocean MicroDuck's existing flooded-chassis and rope-grip models. The water load acts at the trunk, while the rope loads the upper beak and the joints that carry it. The moving lower jaw has no direct rope torque in this model. Provide a positive calibrated jaw length. A dry robot with the rope inactive has zero environmental effort. For telemetry, leave <code>observeGrip</code> enabled so the rope controller receives a grasp point velocity and estimated capacity while the robot is approaching the rope.</p></html>"));
  end evaluate;
end MicroDuckLoads;
