// SPDX-License-Identifier: Apache-2.0
model MeshPlaneProbe
  constant Integer vertexSlots=1343;
  constant Integer edgeSlots=8046;
  input Real vertices[vertexSlots,3]=zeros(vertexSlots,3);
  input Integer edgeStart[vertexSlots+1]=fill(1,vertexSlots+1);
  input Integer neighbor[edgeSlots]=fill(1,edgeSlots);
  input Real bodyOrigin[3]=zeros(3);
  input Real bodyRotation[3,3]=identity(3);
  input Real mountPosition[3]=zeros(3);
  input Real mountOrientation[4]={1,0,0,0};
  input Real meshRadius=0;
  input Real planeOrigin[3]=zeros(3);
  input Real planeNormal[3]={0,0,1};
  input Real margin=0;
  output Real point[3,3];
  output Real gap[3];
  output Real count;
protected
  Real meshOrigin[3];
  Real meshRotation[3,3];
equation
  meshOrigin = bodyOrigin + bodyRotation * mountPosition;
  meshRotation = bodyRotation * Rumoca.LieGroups.SO3.Quat.to_DCM(mountOrientation);
  (point,gap,count)=Rumoca.Collision.MeshPlane.contacts(vertices,edgeStart,neighbor,1,
    meshOrigin,meshRotation,meshRadius,planeOrigin,planeNormal,margin);
end MeshPlaneProbe;
