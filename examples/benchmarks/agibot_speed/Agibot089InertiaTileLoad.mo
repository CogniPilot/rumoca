// SPDX-License-Identifier: Apache-2.0
// Indexed dense inertia load adapted from MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.
model Agibot089InertiaTileLoad "One entry of the indexed SONIC 089 inertia tile"
  function loadEntry
    input Real mass[654];
    input Integer slot "Zero-based packed index with an out-of-range sentinel";
    output Real cell;
  algorithm
    cell := if slot >= 0 and slot < size(mass, 1) then mass[slot + 1] else 0;
  end loadEntry;

  input Real mass[654] = zeros(654);
  input Integer slot = 654;
  output Real cell = loadEntry(mass, slot);
end Agibot089InertiaTileLoad;
