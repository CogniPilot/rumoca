// SPDX-License-Identifier: Apache-2.0
model MicroDuckBoardwalkJointStictionProbe "The airborne first physics substep uses bounded Pollen joint friction at rest"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  parameter Real hipWidth(unit="m") = 0.035;
  extends RumPakStd.Entities.Humanoid.Microduck.ArticulatedPlant(
    rig=A.geometry(hipWidth=hipWidth), final useConstraintDryFriction=true);
  output Real linearWeight[A.bodies] = bodyInverseWeight;
  output Real angularWeight[A.bodies] = referenceInertia.body[:,2];
  output Real coordinateWeight[A.dofs] = jointInverseWeight;
  annotation(experiment(StopTime=0.015));
end MicroDuckBoardwalkJointStictionProbe;
