// SPDX-License-Identifier: Apache-2.0
model MicroDuckPackedGroundConstraintProbe "Generate and assemble arena contact rows in one FMI evaluation"
  extends MicroDuckArenaGround;
  output Real packedRows[rowCapacity * (dofs + 3)];
protected
  function arenaRows
    input Real vertices[vertexCount, 3];
    input Real edgeStart[vertexCount + 1];
    input Real neighbor[edgeCount];
    input Integer firstVertex[meshCount];
    input Integer owner[meshCount];
    input Real meshMount[meshCount, 3];
    input Real meshOrientation[meshCount, 4];
    input Real meshRadius[meshCount];
    input Real planeOrigin[3];
    input Real planeNormal[3];
    input Real margin;
    input Real ballRadius;
    input Real bodyOrigin[bodyCount, 3];
    input Real bodyRotation[bodyCount, 3, 3];
    input Real bodyInverseWeight[bodyCount];
    input Real jointAnchor[bodyCount - 1, 3];
    input Real jointAxis[bodyCount - 1, 3];
    input Real velocity[dofs];
    input Real dryFriction[dofs];
    input Real jointInverseWeight[dofs];
    input Real jointReference[dofs, 2];
    input Real jointImpedance[dofs, 5];
    input Real frictionImpedanceRatio;
    output Real packedRows[rowCapacity * (dofs + 3)];
  protected
    Real jacobian[rowCapacity, dofs];
    Real reference[rowCapacity];
    Real regularization[rowCapacity];
    Real frictionLimit[rowCapacity];
  algorithm
    (jacobian, reference, regularization, frictionLimit) := contactSystem(
      vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation,
      meshRadius, planeOrigin, planeNormal, margin, ballRadius, bodyOrigin, bodyRotation,
      bodyInverseWeight, jointAnchor, jointAxis, velocity, dryFriction, jointInverseWeight,
      jointReference, jointImpedance, frictionImpedanceRatio);
    packedRows := cat(1, {jacobian[div(i - 1, dofs) + 1, mod(i - 1, dofs) + 1]
      for i in 1:rowCapacity * dofs}, reference, regularization, frictionLimit);
  end arenaRows;
equation
  packedRows = arenaRows(vertices, edgeStart, neighbor, firstVertex, bodyIndex,
    meshMount, meshOrientation, meshRadius, planeOrigin, planeNormal, margin, ballRadius,
    bodyOrigin, bodyRotation, bodyInverseWeight, jointAnchor, jointAxis, velocity,
    dryFriction, jointInverseWeight, jointReference, jointImpedance, frictionImpedanceRatio);
end MicroDuckPackedGroundConstraintProbe;
