// SPDX-License-Identifier: Apache-2.0
// Material arithmetic adapted from MuJoCo Warp 4.1.0, collision_core.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Benchmarks.MuJoCo.Warp;
package ContactMaterial "Warp rigid contact material arithmetic"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function frictionFloor
    input Real friction[5];
    output Real coefficient[5];
  algorithm
    coefficient := {max(1e-5, friction[i]) for i in 1:5};
  end frictionFloor;

  function implicitPair
    input Integer priority[2], dimensions[2];
    input Real friction[2, 3], reference[2, 2], impedance[2, 5], adhesion[2];
    output Real material[14] "Dimension, friction, reference, impedance, and adhesion";
  protected
    Real mix, selectedFriction[3], selectedReference[2];
  algorithm
    if priority[1] > priority[2] then
      mix := 1;
      material[1] := dimensions[1];
      selectedFriction := friction[1,:];
      selectedReference := reference[1,:];
      material[14] := adhesion[1];
    elseif priority[2] > priority[1] then
      mix := 0;
      material[1] := dimensions[2];
      selectedFriction := friction[2,:];
      selectedReference := reference[2,:];
      material[14] := adhesion[2];
    else
      mix := 0.5;
      material[1] := max(dimensions[1], dimensions[2]);
      selectedFriction := {max(friction[1,i], friction[2,i]) for i in 1:3};
      material[14] := adhesion[1] + adhesion[2];
      for i in 1:2 loop
        selectedReference[i] := if reference[1,1] > 0 and reference[2,1] > 0
          then fusedMultiplyAdd(mix, reference[1,i], (1 - mix)*reference[2,i])
          else min(reference[1,i], reference[2,i]);
      end for;
    end if;
    material[2:6] := frictionFloor({selectedFriction[1], selectedFriction[1], selectedFriction[2],
      selectedFriction[3], selectedFriction[3]});
    material[7:8] := selectedReference;
    for i in 1:5 loop
      material[i + 8] := fusedMultiplyAdd(mix, impedance[1,i], (1 - mix)*impedance[2,i]);
    end for;
  end implicitPair;
end ContactMaterial;
