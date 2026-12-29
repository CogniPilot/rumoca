// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Simulation.Robotics;
model FloatingEntity "Articulated entity with a body-local collider table"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  extends SampledBody(final nSites=1,final linkCount=rig.bodies);
  final parameter Integer capacity = max(1,rig.selfColliders.shapes+rig.selfColliders.pairs);
  extends FloatingPlant(
    initialPosition=cat(1,spawn.positionENU+Quat.to_DCM(spawn.orientation)*rig.initialPosition[1:3],
      Quat.product(spawn.orientation,rig.initialPosition[4:7]),rig.initialPosition[8:end]),
    final contactCapacity=capacity,contactPoint=points,
    contactBody=cat(1,rig.selfColliders.body,fill(1,capacity-rig.selfColliders.shapes)),
    contactNormal=fill({0,0,1},capacity),contactGap=gaps,activeContacts=rig.selfColliders.shapes,
    gravity={0,0,-world.g},windENU=world.air(position[1:3],time,world.data));
  output Integer count "Active terrain contact witnesses";
  output Real minimumGap(unit="m");
protected
  Real points[capacity,3],gaps[capacity];
  Real terrain(unit="m") "Local horizontal tangent plane under the base";


equation
  sites[1,:]=position[1:3];
  terrain=world.terrain(position[1:3],time,world.data);
  for i in 1:rig.selfColliders.shapes loop
    if rig.selfColliders.packedVertexCount>0 then
      (points[i,:],gaps[i])=Rumoca.Collision.MeshPlane.roundedHullWitness(
        rig.selfColliders.packedVertices,bodyPosition[rig.selfColliders.body[i],:],
        bodyRotation[rig.selfColliders.body[i],:,:],{0,0,1},-terrain,
        rig.selfColliders.sweep[i],rig.selfColliders.vertexStart[i],rig.selfColliders.vertexStart[i+1]-1);
    else
      (points[i,:],gaps[i])=Rumoca.Collision.MeshPlane.roundedHullWitness(
        rig.selfColliders.vertices[i,:,:],bodyPosition[rig.selfColliders.body[i],:],
        bodyRotation[rig.selfColliders.body[i],:,:],{0,0,1},-terrain,rig.selfColliders.sweep[i]);
    end if;
  end for;
  for i in rig.selfColliders.shapes+1:capacity loop
    points[i,:]=zeros(3);
    gaps[i]=Modelica.Constants.inf;
  end for;
  count=sum(if gaps[i]<=contactMargin then 1 else 0 for i in 1:rig.selfColliders.shapes);
  minimumGap=min(gaps);
  rendered.pose.q=Quat.normalize(position[4:7]);
  rendered.linkPose=Rumoca.Simulation.Robotics.linkTransforms(bodyPosition,bodyRotation);
end FloatingEntity;
