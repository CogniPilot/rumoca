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
    annotation(Documentation(info="<html>
<p>Rows correspond to the two geometries. The result packs dimension at index 1, friction
at 2 through 6, reference at 7 and 8, impedance at 9 through 13 and adhesion at 14.</p>
<p>At equal priority the reference entries are averaged if both first reference values
are positive. Otherwise the smaller value in each column is used.</p>
</html>"));
  end implicitPair;
  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.ContactMaterial.implicitPair\">implicitPair</a>
to combine two geometry materials for this benchmark. A higher priority selects one
geometry. At equal priority the larger dimension and componentwise maximum friction
apply, and adhesion values add.</p>
<p>The five friction coefficients have a floor of 0.00001, so zero input friction still
yields a small positive coefficient.</p>
</html>"));
end ContactMaterial;
