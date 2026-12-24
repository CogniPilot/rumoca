// SPDX-License-Identifier: Apache-2.0
// Contact geometry adapted from MuJoCo Warp 4.1.0, collision_primitive_core.py.
// Copyright 2025 The Newton Developers.
model Agibot089PlaneCapsule "Plane-capsule distances, points, and shared frame"
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function dot3
    input Real a[3], b[3];
    output Real value;
  algorithm
    value := fusedMultiplyAdd(a[3], b[3], fusedMultiplyAdd(a[1], b[1], a[2]*b[2]));
  end dot3;

  function normalize
    input Real a[3];
    output Real unit[3];
  protected
    Real length;
  algorithm
    length := sqrt(dot3(a, a));
    for component in 1:3 loop
      unit[component] := if length > 0 then a[component]/length else 0;
    end for;
  end normalize;

  function projectTangent
    input Real hint[3], normal[3];
    output Real tangent[3];
  algorithm
    tangent := crossProduct(normal, crossProduct(hint, normal));
  end projectTangent;

  function makeFrame
    input Real planeNormal[3], axis[3];
    output Real frame[3, 3];
  protected
    Real normal[3], hint[3], tangent[3];
  algorithm
    normal := normalize(planeNormal);
    hint := axis;
    if dot3(hint, hint) < 0.25 then
      hint := if -0.5 < normal[2] and normal[2] < 0.5 then {0, 1, 0} else {0, 0, 1};
    end if;
    tangent := projectTangent(hint, normal);
    if dot3(tangent, tangent) < 1e-12 then
      tangent := projectTangent({1, 0, 0}, normal);
      if dot3(tangent, tangent) < 1e-12 then
        tangent := projectTangent({0, 1, 0}, normal);
      end if;
    end if;
    tangent := normalize(tangent);
    frame[1, :] := normal;
    frame[2, :] := tangent;
    frame[3, :] := crossProduct(normal, tangent);
  end makeFrame;

  function endContact
    input Real normal[3], planePosition[3], center[3], radius;
    output Real contact[4];
  protected
    Real distance, offset;
  algorithm
    distance := dot3(center - planePosition, normal) - radius;
    offset := fusedMultiplyAdd(0.5, distance, radius);
    contact[1] := distance;
    for component in 1:3 loop
      contact[component + 1] := fusedMultiplyAdd(-normal[component], offset, center[component]);
    end for;
  end endContact;

  function planeCapsule
    input Real normal[3], planePosition[3], capsulePosition[3], axis[3], radius, halfLength;
    output Real result[17] "Two distance-position records and the three frame rows";
  protected
    Real segment[3], frame[3, 3];
  algorithm
    frame := makeFrame(normal, axis);
    segment := axis*halfLength;
    result[1:4] := endContact(normal, planePosition, capsulePosition + segment, radius);
    result[5:8] := endContact(normal, planePosition, capsulePosition - segment, radius);
    result[9:17] := cat(1, frame[1, :], frame[2, :], frame[3, :]);
  end planeCapsule;

  input Real planeNormal[3] = {0, 0, 1}, planePosition[3] = zeros(3);
  input Real capsulePosition[3] = {0, 0, 1}, axis[3] = {0, 0, 1};
  input Real radius = 0.1, halfLength = 0.5;
  output Real contacts[17] = planeCapsule(planeNormal, planePosition, capsulePosition, axis, radius, halfLength);
end Agibot089PlaneCapsule;
