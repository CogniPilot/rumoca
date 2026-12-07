// SPDX-License-Identifier: Apache-2.0
partial model MicroDuckGroundGeometry "Mesh, plane and contact parameters of the Pollen arena"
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
  input Real planeOrigin[3] = {0,0,-1};
  input Real planeNormal[3] = {0, 0, 1};
  input Real margin = 0;
  input Real ballRadius = 0.05;
  constant Integer dofs = 26;
  constant Integer contactSlots = 8 "Maximum observed in the 30 s Pollen reference walk";
  constant Integer rowCapacity = 14 + 4 * (contactSlots - 1) + 10
    "Fourteen joint friction rows, four rows per mesh contact and ten for the ball";
  input Real bodyInverseWeight[bodyCount] = ones(bodyCount);
  input Real dryFriction[dofs] = zeros(dofs);
  input Real jointInverseWeight[dofs] = ones(dofs);
  input Real jointReference[dofs, 2] = {{0.02,1} for i in 1:dofs};
  input Real jointImpedance[dofs, 5] = {{0.9,0.95,0.001,0.5,2} for i in 1:dofs};
  input Real frictionImpedanceRatio = 1;
end MicroDuckGroundGeometry;
