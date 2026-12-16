// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package PlaneSphere "Plane and sphere contact geometry in Warp CUDA arithmetic order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function query "Compute the contact point, signed distance, and frame for one candidate pair"
    input Real planePosition[3];
    input Real planeOrientation[4] "Scalar-first world quaternion";
    input Real sphereCenter[3];
    input Real radius;
    input Real margin;
    input Real gap;
    output Real distance;
    output Real point[3];
    output Real frame[3, 3] "Normal followed by the two tangents";
    output Boolean detected;
  protected
    Real rotation[3, 3];
    Real normal[3];
    Real offset[3];
    Real surface;
  algorithm
    rotation := QuaternionKinematics.rotationMatrix(planeOrientation);
    normal := rotation[:, 3];
    offset := sphereCenter - planePosition;
    distance := dot3(offset, normal) - radius;
    surface := fusedMultiplyAdd(0.5, distance, radius);
    for component in 1:3 loop
      point[component] := fusedMultiplyAdd(-normal[component], surface, sphereCenter[component]);
    end for;
    detected := distance < margin + gap;
    frame := if detected then contactFrame(normal) else zeros(3, 3);
  end query;

protected
  function dot3
    input Real a[3];
    input Real b[3];
    output Real product;
  algorithm
    product := fusedMultiplyAdd(a[3], b[3], fusedMultiplyAdd(a[1], b[1], a[2]*b[2]));
  end dot3;

  function normalized
    input Real raw[3];
    output Real unit[3];
  protected
    Real length;
  algorithm
    length := sqrt(dot3(raw, raw));
    unit := if length > 0 then raw/length else zeros(3);
  end normalized;

  function contactFrame
    input Real normal[3];
    output Real frame[3, 3];
  protected
    Real unit[3];
    Real tangentSeed[3];
    Real tangent[3];
    Real projection;
  algorithm
    unit := normalized(normal);
    tangentSeed := if abs(unit[2]) < 0.5 then {0, 1, 0} else {0, 0, 1};
    projection := dot3(unit, tangentSeed);
    for component in 1:3 loop
      tangent[component] := fusedMultiplyAdd(-unit[component], projection, tangentSeed[component]);
    end for;
    tangent := normalized(tangent);
    frame[1, :] := unit;
    frame[2, :] := tangent;
    frame[3, :] := SpatialGeometry.crossProduct(unit, tangent);
  end contactFrame;

  annotation(Documentation(info = "<html>
<p>Evaluates an enabled plane and sphere pair. The plane normal is the
plane frame's third axis. The contact point is midway between the plane
and the nearest point of the sphere. The inclusion margin plus gap
determines detection. Rigid constraint activation uses the margin
without the gap.</p>
<p>Follows
<a href=\"https://github.com/google-deepmind/mujoco_warp/blob/v4.1.0/mujoco_warp/_src/collision_primitive_core.py#L41\">MuJoCo Warp's plane and sphere primitive</a>
and its contact-frame construction.</p>
</html>"));
end PlaneSphere;
