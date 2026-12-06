// SPDX-License-Identifier: Apache-2.0
model MicroDuckBoardwalkJointStictionProbe "The airborne first physics substep uses bounded Pollen joint friction at rest"
  import A = Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics;
  parameter Real hipWidth(unit="m") = 0.035;
  constant Real hull[4,3] = [0,0,-0.01;0.01,0,0.01;0,0.01,0.01;-0.01,-0.01,0.01];
  constant Real adjacency[12] = {2,3,4,1,3,4,1,2,4,1,2,3};
  extends Rumoca.Worlds.Ocean.MicroDuckBoardwalkPlant(
    rig=A.geometry(hipWidth=hipWidth),
    final physicsStepsPerTick=1, final useConstraintDryFriction=true,
    final meshCount=4, final vertexCount=16, final edgeCount=48,
    final vertices=cat(1,hull,hull,hull,hull), final firstVertex={1,5,9,13},
    final edgeStart={3*(i-1)+1 for i in 1:17},
    final neighbor=cat(1,adjacency,adjacency+fill(4.0,12),adjacency+fill(8.0,12),adjacency+fill(12.0,12)),
    final meshRadius=fill(0.02,4));
  output Real linearWeight[A.bodies] = bodyInverseWeight;
  output Real angularWeight[A.bodies] = referenceInertia.body[:,2];
  output Real coordinateWeight[A.dofs] = jointInverseWeight;
  annotation(experiment(StopTime=0.008));
end MicroDuckBoardwalkJointStictionProbe;
