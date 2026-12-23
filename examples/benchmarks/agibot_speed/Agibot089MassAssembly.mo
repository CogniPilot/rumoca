// SPDX-License-Identifier: Apache-2.0
// Arithmetic order adapted from MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.
model Agibot089MassAssembly "Composite inertia and sparse mass entries on resident buffers"
  import Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;

  function appendInertia
    input Real accumulated[10], child[10];
    output Real result[10];
  algorithm
    result := accumulated + child;
  end appendInertia;

  function inertiaMomentum
    input Real inertia[10], motion[6];
    output Real result[6];
  algorithm
    result := RigidBody.inertiaProduct(inertia, motion, true);
  end inertiaMomentum;

  function diagonalEntry
    input Real projected, armature;
    output Real result;
  algorithm
    // The pinned robot has no actuator armature contributions.
    result := (armature + 0.0) + projected;
  end diagonalEntry;

  input Real composite[10] = zeros(10), child[10] = zeros(10);
  input Real motion[6] = zeros(6), momentum[6] = zeros(6);
  input Real projected = 0, armature = 0;
  output Real updated[10] = appendInertia(composite, child);
  output Real projectedMotion[6] = inertiaMomentum(composite, motion);
  output Real entry = RigidBody.spatialDot(motion, momentum);
  output Real diagonal = diagonalEntry(projected, armature);
end Agibot089MassAssembly;
