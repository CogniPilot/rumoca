// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean;
package MicroDuckLoads "Ocean water and rope loads on the articulated MicroDuck"
  import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;
  import Contact = Rumoca.Collision.PyramidalContact;

  function ropeGrip "Rope demand at the beak and the load the two jaw pads can hold"
    input Real target[3](each unit="m") "Rope anchor";
    input Real targetVelocity[3](each unit="m/s");
    input Real beakPosition[3](each unit="m");
    input Real beakVelocity[3](each unit="m/s");
    input Real throat[3] "Unit vector into the jaw throat (the head's -z axis) in world axes";
    input Real jawLength(unit="m");
    input Boolean active "Apply the rope load";
    output Real force[3](each unit="N") "Rope force on the beak in world axes; zero when inactive";
    output Real utilization "Demand divided by the grip capacity; zero when inactive";
    output Real capacity(unit="N") "Two-pad grip capacity";
    output Real demand[3](each unit="N") "Spring-damper rope demand";
    output Real loadMagnitude(unit="N");
    output Real seating "How far the demand points into the throat, 0 to 1";
  algorithm
    demand := 210 * (target - beakPosition) + 5 * (targetVelocity - beakVelocity);
    loadMagnitude := sqrt(demand * demand);
    // An inward load seats the bar in the throat. An outward load relies on pad friction.
    seating := max(0, -demand * throat / max(0.001, loadMagnitude));
    capacity := 0.346 * 1.0 / jawLength * (1.1 + 0.7 * seating);
    utilization := if active then loadMagnitude / capacity else 0;
    force := if active then demand * min(1, capacity / max(0.01, loadMagnitude)) else zeros(3);
  end ropeGrip;

  function floodedChassis "Estimated displacement and drag of the flooded, open MicroDuck chassis"
    input Real waterHeight(unit="m") "Free surface";
    input Real trunkHeight(unit="m") "Trunk origin elevation";
    input Real relativeVelocity[3](each unit="m/s") "Trunk velocity relative to the water, world axes";
    input Real angularVelocity[3](each unit="rad/s") "Trunk angular velocity, world axes";
    output Real force[3](each unit="N") "At the trunk origin, world axes";
    output Real torque[3](each unit="N.m") "Drag couple, world axes";
    output Real immersedFraction;
  algorithm
    immersedFraction := min(1, max(0, (waterHeight - trunkHeight + 0.09) / 0.18));
    force := immersedFraction * ({0,0,1025 * 9.80665 * 0.00048}
      - 7.2 * sqrt(relativeVelocity * relativeVelocity) * relativeVelocity);
    torque := -immersedFraction * 0.006 * sqrt(angularVelocity * angularVelocity) * angularVelocity;
  end floodedChassis;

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
    input Real windENU[3]=zeros(3);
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
    relativeVelocity := velocity[1:3] - waterVelocity;
    angularVelocity := bodyRotation[1,:,:] * velocity[4:6];
    (waterForce, waterTorque, immersedFraction) := floodedChassis(waterHeight, bodyPosition[1,3], relativeVelocity, angularVelocity);
    if immersedFraction > 0 then
      effort[1:3] := waterForce;
      effort[4:6] := transpose(bodyRotation[1,:,:]) * waterTorque;
    end if;

    effort[1:6] := effort[1:6]+RumPakStd.Entities.Microduck.airLoad(
      windENU,velocity[1:3],bodyRotation[1,:,:],velocity[4:6],immersedFraction);
    if gripActive > 0.5 or observeGrip then
      beakPosition := bodyPosition[A.headBody,:] + bodyRotation[A.headBody,:,:] * A.beakInHead;
      (linearJacobian,) := Contact.pointJacobians(A.headBody, A.dofs, A.parent,
        A.firstDof, A.dofCount, A.bodyJoint, bodyPosition, bodyRotation,
        bodyPosition[2:A.bodies,:], jointAxis, beakPosition);
      beakVelocity := linearJacobian * velocity;
      (gripForce, gripUtilization, gripCapacity, demand, loadMagnitude, seating) := ropeGrip(gripTarget, gripVelocity,
        beakPosition, beakVelocity, bodyRotation[A.headBody,:,:] * {0,0,-1}, jawLength, gripActive > 0.5);
      if gripActive > 0.5 then
        effort := effort + transpose(linearJacobian) * gripForce;
      end if;
    end if;
    annotation(Documentation(info="<html><p>These are the Ocean MicroDuck's existing flooded-chassis and rope-grip models. The water load acts at the trunk, while the rope loads the upper beak and the joints that carry it. The moving lower jaw has no direct rope torque in this model. Provide a positive calibrated jaw length. The exposed chassis experiences drag relative to the local air. For telemetry, leave <code>observeGrip</code> enabled so the rope controller receives a grasp point velocity and estimated capacity while the robot is approaching the rope.</p></html>"));
  end evaluate;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://RumPakStd.Worlds.Ocean.MicroDuckLoads.evaluate\">evaluate</a>
to inspect the water and rope forces on the articulated model. Supply water level in
metres and local current in m/s in the plant's east, north, up frame. The default
water level is −1000 m, so set it explicitly for an immersion experiment.</p>
<p>The effort vector begins with world force and trunk-local torque, followed by joint
torques. Rope loading starts above <code>gripActive=0.5</code>. The default
<code>observeGrip=true</code> also reports beak motion with the rope inactive.</p>
</html>"));
end MicroDuckLoads;
