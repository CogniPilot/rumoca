// SPDX-License-Identifier: Apache-2.0
// Adapted from MuJoCo Warp 4.1.0, collision_primitive_core.py, collision_core.py and sort.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089PlaneCapsule "Plane-capsule distances, points, and shared frame"
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;
  import Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics.rotationMatrix;
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactMaterial.implicitPair;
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
    Real positive[3], negative[3], frame[3, 3];
  algorithm
    frame := makeFrame(normal, axis);
    for component in 1:3 loop
      positive[component] := fusedMultiplyAdd(axis[component], halfLength, capsulePosition[component]);
      negative[component] := fusedMultiplyAdd(-axis[component], halfLength, capsulePosition[component]);
    end for;
    result[1:4] := endContact(normal, planePosition, positive, radius);
    result[5:8] := endContact(normal, planePosition, negative, radius);
    result[9:17] := cat(1, frame[1, :], frame[2, :], frame[3, :]);
  end planeCapsule;

  function fromFrames
    input Real planePosition[3], planeOrientation[4], capsulePosition[3], capsuleOrientation[4];
    input Real radius, halfLength;
    output Real samples[17];
  protected
    Real planeRotation[3, 3], capsuleRotation[3, 3];
  algorithm
    planeRotation := rotationMatrix(planeOrientation);
    capsuleRotation := rotationMatrix(capsuleOrientation);
    samples := planeCapsule(planeRotation[:, 3], planePosition, capsulePosition,
      capsuleRotation[:, 3], radius, halfLength);
  end fromFrames;

  function detectedContact
    input Real distance, margin1, margin2, gap1, gap2;
    output Boolean detected;
  algorithm
    detected := distance < (margin1 + margin2) + (gap1 + gap2);
  end detectedContact;

  function implicitMaterial
    input Integer priority[2], dimensions[2];
    input Real margin1, margin2;
    input Real friction[2, 3], reference[2, 2], impedance[2, 5];
    output Real values[14] "Margin, dimension, friction, reference and impedance";
  protected
    Real material[14];
  algorithm
    material := implicitPair(priority, dimensions, friction, reference, impedance, {0, 0});
    values[1] := margin1 + margin2;
    values[2:14] := material[1:13];
  end implicitMaterial;

  function secondEndpointFirst
    input Real first[4], second[4] "Distance followed by position";
    output Boolean beforeFirst;
  algorithm
    beforeFirst := if second[2] <> first[2] then second[2] < first[2]
      elseif second[3] <> first[3] then second[3] < first[3]
      elseif second[4] <> first[4] then second[4] < first[4]
      else second[1] < first[1];
  end secondEndpointFirst;

  input Real planeNormal[3] = {0, 0, 1}, planePosition[3] = zeros(3);
  input Real capsulePosition[3] = {0, 0, 1}, axis[3] = {0, 0, 1};
  input Real radius = 0.1, halfLength = 0.5;
  output Real contacts[17] = planeCapsule(planeNormal, planePosition, capsulePosition, axis, radius, halfLength);
  input Real planeOrientation[4] = {1, 0, 0, 0}, capsuleOrientation[4] = {1, 0, 0, 0};
  input Real distance = 0, margin1 = 0, margin2 = 0, gap1 = 0, gap2 = 0;
  output Real contactsFromFrames[17] = fromFrames(planePosition, planeOrientation, capsulePosition,
    capsuleOrientation, radius, halfLength);
  output Boolean detected = detectedContact(distance, margin1, margin2, gap1, gap2);
  input Integer priority[2] = {0, 0}, dimensions[2] = {3, 3};
  input Real friction[2, 3] = [1, 0.005, 0.0001; 1, 0.005, 0.0001];
  input Real reference[2, 2] = [0.02, 1; 0.02, 1];
  input Real impedance[2, 5] = [0.9, 0.95, 0.001, 0.5, 2; 0.9, 0.95, 0.001, 0.5, 2];
  output Real material[14] = implicitMaterial(priority, dimensions, margin1, margin2,
    friction, reference, impedance);
  input Real first[4] = zeros(4), second[4] = zeros(4);
  output Boolean reverse = secondEndpointFirst(first, second);
end Agibot089PlaneCapsule;
