// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
// Zero-margin specialization of MuJoCo Warp 3.8.1 collision_driver.py,
// _broadphase_filter and _nxn_broadphase. Uses the same six separating
// axes as the Pollen mesh-pair filter, including for boxes and heightfields.
within;
model BacklashBroadphase "Candidate mask for Velocity2's enabled geometry pairs"
  input Real positionA[3] = zeros(3), positionB[3] = zeros(3);
  input Real rotationA[3,3] = identity(3), rotationB[3,3] = identity(3);
  input Real boundA[7] = ones(7), boundB[7] = ones(7)
    "Bounding radius, local center and three half lengths";
  output Boolean overlap = PollenConvex.overlaps(
    positionA,positionB,rotationA,rotationB,boundA,boundB);
end BacklashBroadphase;
