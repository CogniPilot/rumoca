// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package PlaneSphere "Native plane-sphere narrow phase"
  function query "Find a rigid contact and complete its frame"
    input Real planePosition[3];
    input Real planeRotation[3, 3];
    input Real sphereCenter[3];
    input Real radius;
    input Real margin;
    input Real gap;
    output Integer contactCount;
    output Real distance;
    output Real point[3];
    output Real frame[3, 3];
  protected
    Real normal[3];
    Real height;
    Real shift;
  algorithm
    normal := planeRotation[:, 3];
    height := BLAS.dot3(sphereCenter - planePosition, normal);
    if height > (margin + gap) + radius then
      contactCount := 0;
      distance := 0;
      point := zeros(3);
      frame := zeros(3, 3);
    else
      contactCount := 1;
      distance := height - radius;
      shift := -distance/2 - radius;
      point := sphereCenter + normal*shift;
      frame := contactFrame(normal);
    end if;
  end query;

  function contactFrame "Construct the native orthonormal frame for an absent tangent"
    input Real direction[3] "Third column of the plane rotation";
    output Real frame[3, 3];
  protected
    Real normal[3];
    Real tangent[3];
    Real seed[3];
    Real scale;
  algorithm
    scale := 1/sqrt(BLAS.dot3(direction, direction));
    normal := direction*scale;
    seed := if abs(normal[2]) < 0.5 then {0, 1, 0} else {0, 0, 1};
    tangent := SpatialGeometry.crossProduct(SpatialGeometry.crossProduct(normal, seed), normal);
    scale := 1/sqrt(BLAS.dot3(tangent, tangent));
    tangent := tangent*scale;
    frame := {normal, tangent, SpatialGeometry.crossProduct(normal, tangent)};
  end contactFrame;

  annotation(Documentation(info = "<html>
<p>Follows the native non-speculative
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_collision_primitive.c\">plane-sphere query</a>.
A contact within the gap is reported but generates no constraint rows.
The frame uses the double cross product in <code>mju_makeFrame</code>.
For a unit normal the perpendicular length is at least one half with
either selected seed, so the native fallback for a parallel tangent
cannot occur.</p>
</html>"));
end PlaneSphere;
