// SPDX-License-Identifier: Apache-2.0
// Arithmetic adapted from MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.
model Agibot089CenterOfMass "Resident subtree centers, body inertias and joint motion axes"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;

  function initialMoment
    input Real position[3], mass;
    output Real result[3];
  algorithm
    result := position*mass;
  end initialMoment;

  function accumulateMoment
    input Real mass, position[3], prior[3];
    output Real result[3];
  algorithm
    for component in 1:3 loop
      result[component] := fusedMultiplyAdd(position[component], mass, prior[component]);
    end for;
  end accumulateMoment;

  function shiftedRotationAxes
    input Real orientation[4];
    input Real center[3], anchor[3];
    output Real result[3, 6];
  algorithm
    result := SpatialGeometry.rotationalAxes(orientation, center - anchor);
  end shiftedRotationAxes;

  function shiftedHingeAxis
    input Real direction[3], center[3], anchor[3];
    output Real result[6];
  algorithm
    result := SpatialGeometry.angularAxis(direction, center - anchor);
  end shiftedHingeAxis;

  input Real position[3] = zeros(3), mass = 1, prior[3] = zeros(3);
  input Real orientation[4] = {1, 0, 0, 0}, principal[3] = ones(3), rootCenter[3] = zeros(3);
  input Real anchor[3] = zeros(3), direction[3] = {1, 0, 0};
  output Real seed[3] = initialMoment(position, mass);
  output Real moment[3] = accumulateMoment(mass, position, prior);
  output Real center[3] = SpatialGeometry.centerFromMoment(prior, mass, position);
  output Real inertia[10] = SpatialGeometry.bodyInertia(position, orientation, mass, principal, rootCenter);
  output Real rotations[3, 6] = shiftedRotationAxes(orientation, rootCenter, anchor);
  output Real hinge[6] = shiftedHingeAxis(direction, rootCenter, anchor);
end Agibot089CenterOfMass;
