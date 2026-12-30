// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
// Adapted from MuJoCo Warp 3.8.1, _src/collision_gjk.py and collision_convex.py.
within;
model BacklashBoxMesh "Velocity2 box or self mesh vs mesh with zero margin"
  input Real posA[3] = zeros(3), posB[3] = zeros(3);
  input Real rotA[3,3] = identity(3), rotB[3,3] = identity(3);
  input Real a[5029,3] = zeros(5029,3), b[5029,3] = zeros(5029,3);
  input Real tolerance = 1e-6;
  input Integer graphA[235896,1] = fill(1,235896,1), graphB[235896,1] = fill(1,235896,1);
  input Integer kindA = 7;
  output Real pair[33] = PollenConvex.ccd(posA,posB,rotA,rotB,a,b,graphA,graphB,tolerance,kindA);
  input Real normalA[7553,3] = zeros(7553,3), normalB[7553,3] = zeros(7553,3);
  input Integer incidenceA[22,1372] = fill(0,22,1372), incidenceB[22,1372] = fill(0,22,1372);
  input Integer polygonA[113,290] = fill(0,113,290), polygonB[113,290] = fill(0,113,290);
  output Real points[4,14] = PollenManifold.contactsForKind(pair,posA,posB,rotA,rotB,a,b,
    normalA,normalB,incidenceA,incidenceB,polygonA,polygonB,kindA);
end BacklashBoxMesh;
