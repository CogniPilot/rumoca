// SPDX-License-Identifier: Apache-2.0
model MicroDuckPackedGroundProbe "Batched Pollen mesh contacts with a shared convex-hull graph"
  constant Integer meshCount = 10;
  constant Integer bodyCount = 17;
  constant Integer vertexCount = 6160;
  constant Integer edgeCount = 36840;
  input Real vertices[vertexCount, 3] = zeros(vertexCount, 3);
  input Real edgeStart[vertexCount + 1] = fill(1.0, vertexCount + 1);
  input Real neighbor[edgeCount] = fill(1.0, edgeCount);
  input Integer firstVertex[meshCount] = fill(1, meshCount);
  input Integer bodyIndex[meshCount] = fill(1, meshCount);
  input Real meshMount[meshCount, 3] = zeros(meshCount, 3);
  input Real meshOrientation[meshCount, 4] = {{1, 0, 0, 0} for i in 1:meshCount};
  input Real meshRadius[meshCount] = zeros(meshCount);
  input Real bodyOrigin[bodyCount, 3] = zeros(bodyCount, 3);
  input Real bodyRotation[bodyCount, 3, 3] = {identity(3) for i in 1:bodyCount};
  input Real planeOrigin[3] = zeros(3);
  input Real planeNormal[3] = {0, 0, 1};
  input Real margin = 0;
  output Real point[meshCount, 3, 3];
  output Real gap[meshCount, 3];
  output Real count[meshCount];
  input Real ballRadius = 0.05;
  output Real sphereGap;
  output Real spherePoint[3];
  output Real contactFrame[3,3];
protected
  Rumoca.Collision.ContactPoint ball;
  function contacts
    input Real vertices[vertexCount, 3];
    input Real edgeStart[vertexCount + 1];
    input Real neighbor[edgeCount];
    input Integer firstVertex[meshCount];
    input Integer bodyIndex[meshCount];
    input Real meshMount[meshCount, 3];
    input Real meshOrientation[meshCount, 4];
    input Real meshRadius[meshCount];
    input Real bodyOrigin[bodyCount, 3];
    input Real bodyRotation[bodyCount, 3, 3];
    input Real planeOrigin[3];
    input Real planeNormal[3];
    input Real margin;
    output Real point[meshCount, 3, 3];
    output Real gap[meshCount, 3];
    output Real count[meshCount];
  protected
    Real meshOrigin[3];
    Real meshRotation[3, 3];
    Real localPoint[3, 3];
    Real localGap[3];
    Real localCount;
    Integer body;
  algorithm
    point := zeros(meshCount, 3, 3);
    gap := zeros(meshCount, 3);
    count := zeros(meshCount);
    for mesh in 1:meshCount loop
      body := bodyIndex[mesh];
      meshOrigin := bodyOrigin[body,:] + bodyRotation[body,:,:] * meshMount[mesh,:];
      if planeNormal * (meshOrigin - planeOrigin) - meshRadius[mesh] <= margin then
        meshRotation := bodyRotation[body,:,:] * Rumoca.LieGroups.SO3.Quat.to_DCM(meshOrientation[mesh,:]);
        (localPoint, localGap, localCount) := Rumoca.Collision.MeshPlane.contacts(
          vertices, edgeStart, neighbor, firstVertex[mesh], meshOrigin, meshRotation,
          meshRadius[mesh], planeOrigin, planeNormal, margin);
        point[mesh,:,:] := localPoint;
        gap[mesh,:] := localGap;
        count[mesh] := localCount;
      end if;
    end for;
  end contacts;
equation
  ball = Rumoca.Collision.planeSphere(planeOrigin,planeNormal,bodyOrigin[bodyCount,:],zeros(3),ballRadius);
  sphereGap = ball.gap;
  spherePoint = 0.5*(ball.armB+bodyOrigin[bodyCount,:]+ball.armA);
  contactFrame = Rumoca.Collision.MeshPlane.contactFrame(planeNormal);
  (point,gap,count) = contacts(vertices,edgeStart,neighbor,firstVertex,bodyIndex,meshMount,meshOrientation,
    meshRadius,bodyOrigin,bodyRotation,planeOrigin,planeNormal,margin);
end MicroDuckPackedGroundProbe;
