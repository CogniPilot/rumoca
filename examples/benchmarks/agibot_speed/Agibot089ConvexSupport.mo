// SPDX-License-Identifier: Apache-2.0
// Support and simplex arithmetic adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089ConvexSupport "Sphere, capsule, box, and mesh support arithmetic"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics.rotationMatrix;

  function projection
    input Real a[3], b[3];
    output Real value;
  algorithm
    value := fusedMultiplyAdd(a[3], b[3], fusedMultiplyAdd(a[1], b[1], a[2]*b[2]));
  end projection;

  function localDirection
    input Real rotation[3, 3], direction[3];
    input Boolean roundYFirst;
    output Real local[3];
  protected
    Real xy;
  algorithm
    for column in 1:3 loop
      // Capsule and mesh support in the pinned Warp cubin round the Y product first.
      xy := if roundYFirst then fusedMultiplyAdd(rotation[1, column], direction[1], rotation[2, column]*direction[2])
        else fusedMultiplyAdd(rotation[2, column], direction[2], rotation[1, column]*direction[1]);
      local[column] := fusedMultiplyAdd(rotation[3, column], direction[3], xy);
    end for;
  end localDirection;

  function sphereSupport
    input Real origin[3], direction[3], radius, margin;
    output Real point[3];
  protected
    Real offset;
  algorithm
    offset := fusedMultiplyAdd(0.5, margin, radius);
    for component in 1:3 loop
      point[component] := fusedMultiplyAdd(direction[component], offset, origin[component]);
    end for;
  end sphereSupport;

  function capsuleLocalSupport
    input Real direction[3], radius, halfLength;
    output Real point[3];
  algorithm
    point[1:2] := direction[1:2]*radius;
    point[3] := fusedMultiplyAdd(if direction[3] < 0 then -1 else 1, halfLength, direction[3]*radius);
  end capsuleLocalSupport;

  function boxLocalSupport
    input Real extent[3], direction[3];
    output Real result[4] "Local vertex and its zero-based index";
  algorithm
    for component in 1:3 loop
      result[component] := if direction[component] < 0 then -extent[component] else extent[component];
    end for;
    result[4] := (if direction[1] < 0 then 0 else 1) + (if direction[2] < 0 then 0 else 2)
      + (if direction[3] < 0 then 0 else 4);
  end boxLocalSupport;

  function worldSupport
    input Real rotation[3, 3], localPoint[3], origin[3], direction[3], margin;
    output Real point[3];
  protected
    Real xy;
  algorithm
    for row in 1:3 loop
      // The pinned CUDA kernels round the Y product before fusing X and Z.
      xy := fusedMultiplyAdd(rotation[row, 1], localPoint[1], rotation[row, 2]*localPoint[2]);
      point[row] := fusedMultiplyAdd(rotation[row, 3], localPoint[3], xy) + origin[row];
      if margin > 0 then
        point[row] := fusedMultiplyAdd(direction[row], 0.5*margin, point[row]);
      end if;
    end for;
  end worldSupport;

  function sameSign
    input Real a, b;
    output Boolean match;
  algorithm
    match := (a > 0 and b > 0) or (a < 0 and b < 0);
  end sameSign;

  function vertexSum
    input Integer count;
    input Real weights[4], vertices[4, 3];
    output Real point[3];
  protected
    Integer terms;
  algorithm
    terms := if count >= 1 and count <= 3 then count else 4;
    for axis in 1:3 loop
      // The reference rounds the second product before accumulating the first.
      point[axis] := if terms == 1 then weights[1]*vertices[1, axis] else
        fusedMultiplyAdd(weights[1], vertices[1, axis], weights[2]*vertices[2, axis]);
      for vertex in 3:4 loop
        if vertex <= terms then
          point[axis] := fusedMultiplyAdd(weights[vertex], vertices[vertex, axis], point[axis]);
        end if;
      end for;
    end for;
  end vertexSum;

  function segmentWeights
    input Real a[3], b[3];
    output Real weights[2];
  protected
    Real edge[3], projected[3], scale, delta, c1, c2;
    Integer axis;
  algorithm
    edge := b - a;
    scale := -projection(b, edge)/projection(edge, edge);
    for i in 1:3 loop
      projected[i] := fusedMultiplyAdd(scale, edge[i], b[i]);
    end for;
    axis := 1;
    for i in 2:3 loop
      if abs(edge[i]) >= abs(edge[axis]) then
        axis := i;
      end if;
    end for;
    delta := a[axis] - b[axis];
    c1 := projected[axis] - b[axis];
    c2 := a[axis] - projected[axis];
    weights := if sameSign(delta, c1) and sameSign(delta, c2)
      then {c1/delta, c2/delta} else {0, 1};
  end segmentWeights;

  function projectedCross
    input Real a[3], b[3];
    output Real normal[3];
  algorithm
    normal := {
      fusedMultiplyAdd(a[2], b[3], -(a[3]*b[2])),
      fusedMultiplyAdd(a[3], b[1], -(a[1]*b[3])),
      fusedMultiplyAdd(a[1], b[2], -(a[2]*b[1]))};
  end projectedCross;

  function gjkSearchDirection
    input Real closest[3], distance, simplex[4, 3];
    input Integer count;
    input Boolean discreteGeometries;
    output Real result[6] "Search vector followed by the point used in the stopping tests";
  protected
    constant Real minValue = 1e-15;
    Real direction[3], aligned[3], edge[3], normal[3], magnitude, alongEdge, orientation;
  algorithm
    direction := closest/distance;
    aligned := closest;
    if discreteGeometries and distance < 1e-4 then
      if count == 2 then
        edge := simplex[2,:] - simplex[1,:];
        magnitude := projection(edge, edge);
        if magnitude > 1e-30 then
          alongEdge := projection(direction, edge)/magnitude;
          for axis in 1:3 loop
            direction[axis] := fusedMultiplyAdd(-alongEdge, edge[axis], direction[axis]);
          end for;
          magnitude := sqrt(projection(direction, direction));
          if magnitude > minValue then
            direction := direction/magnitude;
            aligned := distance*direction;
          end if;
        end if;
      elseif count == 3 then
        normal := projectedCross(simplex[2,:] - simplex[1,:], simplex[3,:] - simplex[1,:]);
        magnitude := sqrt(projection(normal, normal));
        if magnitude > minValue then
          orientation := if projection(direction, normal) < 0 then -1 else 1;
          direction := orientation*normal/magnitude;
          aligned := distance*direction;
        end if;
      end if;
    end if;
    result[1:3] := direction;
    result[4:6] := aligned;
  end gjkSearchDirection;

  function gjkInitialState
    input Real first[3], second[3], tolerance;
    input Boolean discreteGeometry;
    output Real state[6] "Closest point, norm, duality tolerance, and minimum norm";
  protected
    Real closest[3], distance;
  algorithm
    closest := first - second;
    distance := sqrt(projection(closest, closest));
    if distance < 1e-15 then
      closest := {1, 0, 0};
      distance := 1;
    end if;
    state[1:3] := closest;
    state[4] := distance;
    state[5] := if discreteGeometry then 0 else (0.5*tolerance)*tolerance;
    state[6] := if discreteGeometry then 1e-15 else tolerance;
  end gjkInitialState;

  function gjkStalled
    input Real distance, previousDistance, minimumNorm;
    input Integer activeVertices;
    output Real stop;
  algorithm
    stop := if distance < (if activeVertices > 1 then minimumNorm else 1e-15)
      or abs(previousDistance - distance) < 1e-15 then 1 else 0;
  end gjkStalled;

  function gjkSupportDecision
    input Real direction[3], first[3], second[3], epsilon, cutoff, distance;
    input Integer iteration;
    output Real state[4] "Minkowski point and decision code (continue, converge, or separated)";
  protected
    Real vertex[3], lower;
  algorithm
    vertex := first - second;
    state[1:3] := vertex;
    if iteration > 0 and projection(direction, direction - vertex) < epsilon then
      state[4] := 1;
    else
      lower := projection(direction, vertex);
      state[4] := if lower > 0 and (cutoff == 0 or (cutoff < 1e30 and lower >= cutoff*distance)) then 2 else 0;
    end if;
  end gjkSupportDecision;

  function gjkAdvance
    input Real closest[3], distance;
    input Integer iteration;
    output Real norms[2] "Previous and current norm";
  algorithm
    norms[1] := if iteration == 0 then 0 else distance;
    norms[2] := sqrt(projection(closest, closest));
  end gjkAdvance;

  function gjkWitnessDirection
    input Real closest[3], distance;
    output Real direction[3];
  algorithm
    direction := closest/distance;
  end gjkWitnessDirection;

  function gjkWitnessSeparation
    input Real closest[3], first[3], second[3];
    output Real separated;
  algorithm
    separated := if projection(closest, first - second) > 0 then 1 else 0;
  end gjkWitnessSeparation;

  function gjkDistance
    input Real norm;
    input Integer count;
    input Boolean separated;
    output Real distance;
  algorithm
    distance := if count == 4 and not separated then 0 else norm;
  end gjkDistance;

  function ccdMultipleContacts
    input Integer kinds[2];
    output Boolean supports;
  protected
    Boolean hasFace[2];
  algorithm
    // Pinned MuJoCo geometry codes for cylinder, box, mesh, and capsule.
    hasFace := {kinds[i] == 5 or kinds[i] == 6 or kinds[i] == 7 for i in 1:2};
    supports := (hasFace[1] and hasFace[2]) or (kinds[1] == 3 and hasFace[2]) or
      (hasFace[1] and kinds[2] == 3);
  end ccdMultipleContacts;

  function ccdDiscretePair
    input Integer kinds[2];
    input Real margins[2];
    output Real discretePair;
  protected
    Boolean meshOrBox[2];
  algorithm
    meshOrBox := {kinds[i] == 1 or kinds[i] == 6 or kinds[i] == 7 for i in 1:2};
    discretePair := if meshOrBox[1] and meshOrBox[2] and margins[1] == 0 and margins[2] == 0 then 1 else 0;
  end ccdDiscretePair;

  function ccdShrinkGeometry
    input Integer kinds[2];
    input Real radii[2], margins[2];
    output Real state[6] "Radii and margins for GJK, followed by inflation amounts";
  protected
    Boolean sharedMargin, meshElement;
  algorithm
    sharedMargin := ccdMultipleContacts(kinds) and (margins[1] > 0 or margins[2] > 0);
    meshElement := kinds[1] == 7 and (kinds[2] == 105 or kinds[2] == 999);
    for i in 1:2 loop
      if kinds[i] == 2 or kinds[i] == 3 then
        state[i] := 0;
        state[i + 2] := 0;
        state[i + 4] := fusedMultiplyAdd(0.5, margins[i], radii[i]);
      elseif sharedMargin or (i == 2 and meshElement) then
        state[i] := radii[i];
        state[i + 2] := 0;
        state[i + 4] := 0.5*margins[i];
      else
        state[i] := radii[i];
        state[i + 2] := margins[i];
        state[i + 4] := 0;
      end if;
    end for;
  end ccdShrinkGeometry;

  function ccdShrinkCutoff
    input Real cutoff, margins[2];
    output Real adjusted[3] "Expanded cutoff, restored cutoff, and flag for the shrunk GJK pass";
  protected
    Real total;
  algorithm
    total := margins[1] + margins[2];
    adjusted[1] := cutoff + total;
    adjusted[2] := adjusted[1] - total;
    adjusted[3] := if total > 0 then 1 else 0;
  end ccdShrinkCutoff;

  function ccdGjkDecision
    input Real distance, tolerance;
    input Integer dimension;
    input Boolean separated, shrunk;
    output Real next "0 returns the witness, 1 inflates it, 2 reruns GJK, and 3 runs EPA";
  algorithm
    next := if shrunk then (if distance > tolerance then (if distance == 1e30 then 0 else 1) else 2)
      elseif distance > tolerance or dimension < 2 or separated then 0 else 3;
  end ccdGjkDecision;

  function ccdInflatedContact
    input Real left[3], right[3], distance, margins[2];
    output Real contact[7] "Distance followed by witnesses on the original geometries";
  protected
    Real normal[3];
  algorithm
    normal := manifoldUnitDirection(right - left, false);
    contact[1] := distance - (margins[1] + margins[2]);
    for i in 1:3 loop
      contact[i + 1] := if margins[1] > 0 then fusedMultiplyAdd(margins[1], normal[i], left[i]) else left[i];
      contact[i + 4] := if margins[2] > 0 then fusedMultiplyAdd(-margins[2], normal[i], right[i]) else right[i];
    end for;
  end ccdInflatedContact;

  function ccdEpaContact
    input Real distance;
    input Integer face, kinds[2];
    output Real state[3] "Distance, contact count, and manifold face";
  algorithm
    state := if face == -1 then {1e30, 0, -1}
      else {distance, 1, if ccdMultipleContacts(kinds) then face else -1};
  end ccdEpaContact;

  function ccdDirectManifold
    input Real adjustedDistance, margin;
    input Integer dimension;
    input Boolean needsEpa;
    output Real build;
  algorithm
    build := if not needsEpa and adjustedDistance < margin and dimension > 0 then 1 else 0;
  end ccdDirectManifold;

  function ccdContactFrame
    input Real rawNormal[3];
    output Real frame[3, 3];
  protected
    Real normal[3], seed[3], tangent[3], alongNormal;
  algorithm
    normal := manifoldUnitDirection(rawNormal, false);
    seed := if -0.5 < normal[2] and normal[2] < 0.5 then {0, 1, 0} else {0, 0, 1};
    alongNormal := projection(normal, seed);
    for i in 1:3 loop
      tangent[i] := fusedMultiplyAdd(-normal[i], alongNormal, seed[i]);
    end for;
    tangent := if projection(normal, normal) == 0 then zeros(3) else manifoldUnitDirection(tangent, false);
    frame[1,:] := normal;
    frame[2,:] := tangent;
    frame[3,:] := projectedCross(normal, tangent);
  end ccdContactFrame;

  function ccdContactPosition
    input Real left[3], right[3], origin[3], distance, margin;
    output Real contact[4] "Uninflated distance and world-space midpoint";
  algorithm
    contact[1] := distance + margin;
    for i in 1:3 loop
      contact[i + 1] := fusedMultiplyAdd(0.5, left[i] + right[i], origin[i]);
    end for;
  end ccdContactPosition;

  function ccdFrictionFloor
    input Real friction[5];
    output Real coefficient[5];
  algorithm
    coefficient := {max(1e-5, friction[i]) for i in 1:5};
  end ccdFrictionFloor;

  function ccdGeometryMaterial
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
    material[2:6] := ccdFrictionFloor({selectedFriction[1], selectedFriction[1], selectedFriction[2],
      selectedFriction[3], selectedFriction[3]});
    material[7:8] := selectedReference;
    for i in 1:5 loop
      material[i + 8] := fusedMultiplyAdd(mix, impedance[1,i], (1 - mix)*impedance[2,i]);
    end for;
  end ccdGeometryMaterial;

  function ccdPublication
    input Real distance, margin, gap, adhesion;
    input Integer dimension, pairIds[2];
    output Real publication[4] "Write flag, active flag, dimension, and type bits";
  protected
    Boolean detected, active;
  algorithm
    detected := distance < margin + gap;
    active := distance < margin or (adhesion <> 0 and detected);
    publication[1] := if (pairIds[1] == -2 or not detected) and pairIds[2] == -1 then 0 else 1;
    publication[2] := if active then 1 else 0;
    publication[3] := if adhesion <> 0 and distance >= margin then 1 else dimension;
    publication[4] := (if pairIds[1] >= -1 and detected then 1 else 0) + (if pairIds[2] >= 0 then 2 else 0);
  end ccdPublication;

  function ccdGeometryRotation
    input Real orientation[4];
    input Boolean secondGeometry;
    output Real rotation[3, 3];
  protected
    Real w, x, y, z, xx, zz, wMinusX;
  algorithm
    rotation := rotationMatrix(orientation);
    if secondGeometry then
      // In the five pinned CCD kernels the second geometry reuses a rounded Z square.
      w := orientation[1];
      x := orientation[2];
      y := orientation[3];
      z := orientation[4];
      xx := x*x;
      zz := fusedMultiplyAdd(z, z, 0);
      wMinusX := fusedMultiplyAdd(w, w, -xx);
      rotation[1, 1] := fusedMultiplyAdd(-1, zz, fusedMultiplyAdd(-y, y, fusedMultiplyAdd(w, w, xx)));
      rotation[2, 2] := fusedMultiplyAdd(-1, zz, fusedMultiplyAdd(y, y, wMinusX));
      rotation[3, 3] := fusedMultiplyAdd(1, zz, fusedMultiplyAdd(-y, y, wMinusX));
    end if;
  end ccdGeometryRotation;

  function ccdPairMarginGap
    input Real first[2], second[2] "Geometry margin and gap";
    output Real combined[2];
  algorithm
    combined := first + second;
  end ccdPairMarginGap;

  function ccdPairOrigin
    input Real first[3], second[3], gap;
    input Integer sensorId;
    output Real placement[4] "Second geometry in the first geometry's frame, and the GJK cutoff";
  algorithm
    placement[1:3] := second - first;
    placement[4] := if sensorId >= 0 then 1e32 else gap;
  end ccdPairOrigin;

  function ccdPairDistance
    input Real inflated, margin, gap;
    input Integer sensorId;
    output Real result[2] "Uninflated distance and flag for processing the contact";
  algorithm
    result[1] := inflated + margin;
    result[2] := if inflated >= gap and sensorId < 0 then 0 else 1;
  end ccdPairDistance;

  function planeProjection
    input Real a[3], b[3], c[3];
    output Real point[3];
    output Boolean degenerate;
  protected
    Real edge21[3], edge31[3], edge32[3], normal[3], offset, normalSquared;
  algorithm
    edge21 := b - a;
    edge31 := c - a;
    edge32 := c - b;
    normal := projectedCross(edge32, edge21);
    offset := projection(normal, b);
    normalSquared := projection(normal, normal);
    if normalSquared == 0 then
      point := zeros(3);
      degenerate := true;
    elseif offset <> 0 and normalSquared > 1e-15 then
      point := (offset/normalSquared)*normal;
      degenerate := false;
    else
      normal := projectedCross(edge21, edge31);
      offset := projection(normal, a);
      normalSquared := projection(normal, normal);
      if normalSquared == 0 then
        point := zeros(3);
        degenerate := true;
      elseif offset <> 0 and normalSquared > 1e-15 then
        point := (offset/normalSquared)*normal;
        degenerate := false;
      else
        normal := projectedCross(edge31, edge32);
        point := (projection(normal, c)/projection(normal, normal))*normal;
        degenerate := false;
      end if;
    end if;
  end planeProjection;

  function epaFaceGeometry
    input Real first[3], second[3], third[3], center[3];
    output Real result[5] "Outward projection, its squared norm, and face validity";
  protected
    Real point[3];
    Boolean degenerate;
  algorithm
    (point, degenerate) := planeProjection(third, second, first);
    if not degenerate and projection(point, first - center) < 0 then
      point := -point;
    end if;
    result[1:3] := point;
    result[4] := if degenerate then 0 else projection(point, point);
    result[5] := if degenerate then 0 else 1;
  end epaFaceGeometry;

  function epaSeedCenter
    input Real simplex[4, 3];
    input Integer count;
    output Real center[3];
  protected
    Real sumPair[3], sumTriple[3];
  algorithm
    sumPair := simplex[1,:] + simplex[2,:];
    sumTriple := sumPair + simplex[3,:];
    center := if count == 2 then 0.5*sumPair elseif count == 3 then (1/3)*sumTriple
      else 0.25*(sumTriple + simplex[4,:]);
  end epaSeedCenter;

  function epaSeedFaces
    input Integer dimension "Number of GJK simplex vertices";
    output Real faces[6, 3] "Zero-based simplex vertex indices in attachment order";
  algorithm
    faces := if dimension == 2 then [0, 2, 3; 0, 4, 2; 0, 3, 4; 1, 3, 2; 1, 2, 4; 1, 4, 3]
      elseif dimension == 3 then [4, 0, 1; 4, 2, 0; 4, 1, 2; 3, 1, 0; 3, 0, 2; 3, 2, 1]
      else [0, 1, 2; 0, 3, 1; 0, 2, 3; 3, 2, 1; -1, -1, -1; -1, -1, -1];
  end epaSeedFaces;

  function epaTetraFaceChoice
    input Real depth, nearest;
    input Integer face;
    output Real choice[2] "Boundary and nearest-face flags";
  algorithm
    choice[1] := if depth < 1e-17 then 1 else 0;
    choice[2] := if face == 0 or (if face == 1 then not (nearest < depth) else depth < nearest)
      then 1 else 0;
  end epaTetraFaceChoice;

  function epaSameSide
    input Real first[3], second[3], third[3], opposite[3];
    output Boolean same;
  protected
    Real normal[3], vertexSide, originSide;
  algorithm
    normal := projectedCross(second - first, third - first);
    vertexSide := projection(normal, opposite - first);
    // The EPA containment test rounds the X product of the origin projection first.
    originSide := fusedMultiplyAdd(normal[3], -first[3],
      fusedMultiplyAdd(normal[2], -first[2], normal[1]*(-first[1])));
    same := (vertexSide > 0 and originSide > 0) or (vertexSide < 0 and originSide < 0);
  end epaSameSide;

  function epaContainsOrigin
    input Real simplex[4, 3];
    output Boolean contained;
  algorithm
    contained := epaSameSide(simplex[1,:], simplex[2,:], simplex[3,:], simplex[4,:]) and
      epaSameSide(simplex[2,:], simplex[3,:], simplex[4,:], simplex[1,:]) and
      epaSameSide(simplex[3,:], simplex[4,:], simplex[1,:], simplex[2,:]) and
      epaSameSide(simplex[4,:], simplex[1,:], simplex[2,:], simplex[3,:]);
  end epaContainsOrigin;

  function epaTetraStatus
    input Real simplex[4, 3], nearest;
    output Real status;
  algorithm
    status := if epaContainsOrigin(simplex) then 0 elseif nearest > 1e-15 then 12 else -1;
  end epaTetraStatus;

  function epaSeedLength
    input Real vector[3];
    input Boolean roundX;
    output Real length;
  algorithm
    length := sqrt(if roundX then fusedMultiplyAdd(vector[3], vector[3],
      fusedMultiplyAdd(vector[2], vector[2], vector[1]*vector[1])) else projection(vector, vector));
  end epaSeedLength;

  function epaSeedSegmentDirections
    input Real first[3], second[3];
    output Real directions[3, 3];
  protected
    constant Real sin120 = 0.86602540378;
    Real axis[3], unitAxis[3], basis[3], rotation[3, 3], direction[3, 3], least;
    Integer selected;
  algorithm
    axis := second - first;
    selected := 1;
    least := 1e30;
    for i in 1:3 loop
      if abs(axis[i]) < least then
        selected := i;
        least := abs(axis[i]);
      end if;
    end for;
    basis := {if selected == i then 1 else 0 for i in 1:3};
    unitAxis := axis/epaSeedLength(axis, false);
    // The X/Z pair contracts the sine product after rounding the shared axis product.
    rotation := [
      fusedMultiplyAdd(unitAxis[1]*unitAxis[1], 1.5, -0.5),
      fusedMultiplyAdd(unitAxis[1]*unitAxis[2], 1.5, -unitAxis[3]*sin120),
      fusedMultiplyAdd(unitAxis[2], sin120, (unitAxis[1]*unitAxis[3])*1.5);
      fusedMultiplyAdd(unitAxis[2]*unitAxis[1], 1.5, unitAxis[3]*sin120),
      fusedMultiplyAdd(unitAxis[2]*unitAxis[2], 1.5, -0.5),
      fusedMultiplyAdd(unitAxis[2]*unitAxis[3], 1.5, -unitAxis[1]*sin120);
      fusedMultiplyAdd(-unitAxis[2], sin120, (unitAxis[1]*unitAxis[3])*1.5),
      fusedMultiplyAdd(unitAxis[2]*unitAxis[3], 1.5, unitAxis[1]*sin120),
      fusedMultiplyAdd(unitAxis[3]*unitAxis[3], 1.5, -0.5)];
    direction[1,:] := projectedCross(basis, axis);
    direction[2,:] := manifoldRotateNormal(rotation, direction[1,:], 0);
    direction[3,:] := manifoldRotateNormal(rotation, direction[2,:], 0);
    for i in 1:3 loop
      directions[i,:] := direction[i,:]/epaSeedLength(direction[i,:], false);
    end for;
  end epaSeedSegmentDirections;

  function epaSeedSegmentStatus
    input Real vertices[5, 3];
    output Real status;
  protected
    Real direction[3], a[3], b[3], c[3], volume[3];
  algorithm
    direction := vertices[2,:] - vertices[1,:];
    a := vertices[3,:] - vertices[1,:];
    b := vertices[4,:] - vertices[1,:];
    c := vertices[5,:] - vertices[1,:];
    volume := {projection(a, projectedCross(b, direction)), projection(b, projectedCross(c, direction)),
      projection(c, projectedCross(a, direction))};
    status := if (volume[1] >= 0 and volume[2] >= 0 and volume[3] >= 0) or
                 (volume[1] <= 0 and volume[2] <= 0 and volume[3] <= 0) then 0 else 1;
  end epaSeedSegmentStatus;

  function epaSeedTriangleNormal
    input Real simplex[3, 3];
    output Real normal[4] "Unit normal and triangle degeneracy flag";
  protected
    Real raw[3], length;
  algorithm
    raw := projectedCross(simplex[2,:] - simplex[1,:], simplex[3,:] - simplex[1,:]);
    length := epaSeedLength(raw, false);
    normal[1:3] := if length < 1e-15 then zeros(3) else raw/length;
    normal[4] := if length < 1e-15 then 1 else 0;
  end epaSeedTriangleNormal;

  function epaSeedTriangleIntersects
    input Real simplex[3, 3], point[3];
    output Boolean intersects;
  protected
    Real weights[3], projected[3];
  algorithm
    weights := triangleAffine(simplex[1,:], simplex[2,:], simplex[3,:], point);
    if weights[1] < 0 or weights[2] < 0 or weights[3] < 0 then
      intersects := false;
    else
      for axis in 1:3 loop
        projected[axis] := projection(weights, simplex[:,axis]);
      end for;
      intersects := epaSeedLength(projected - point, true) < 1e-15;
    end if;
  end epaSeedTriangleIntersects;

  function epaSeedTriangleStatus
    input Real vertices[5, 3], distance;
    output Real status;
  algorithm
    if epaSeedTriangleIntersects(vertices[1:3,:], vertices[4,:]) then
      status := 3;
    elseif epaSeedTriangleIntersects(vertices[1:3,:], vertices[5,:]) then
      status := 4;
    elseif distance > 1e-5 and not epaContainsOrigin(vertices[1:4,:]) and
           not epaContainsOrigin([vertices[1:3,:]; vertices[5:5,:]]) then
      status := 5;
    else
      status := 0;
    end if;
  end epaSeedTriangleStatus;

  function epaSeedBoundaryStatus
    input Real depth;
    input Integer count, face;
    output Real status;
  algorithm
    status := if depth < 1e-10 then (if count == 2 then -1 else 6 + face) else 0;
  end epaSeedBoundaryStatus;

  function epaRebuildSimplex
    input Real left[3, 3], right[3, 3];
    output Real simplex[3, 3];
  algorithm
    simplex := left - right;
  end epaRebuildSimplex;

  function epaSimplexFace
    input Integer dimension;
    output Real layout[5] "Three zero-based GJK vertices, encoded EPA face, and face slot";
  algorithm
    layout := {0, if dimension > 1 then 1 else 0, if dimension > 2 then 2 else 0, 1024 + 2*1048576, 0};
  end epaSimplexFace;

  function epaSearchDirection
    input Real projectionPoint[3], squaredDepth;
    output Real state[4] "Lower bound and normalized direction";
  algorithm
    state[1] := sqrt(squaredDepth);
    state[2:4] := projectionPoint/state[1];
  end epaSearchDirection;

  function epaUpdateBounds
    input Real projectionPoint[3], first[3], second[3], lower, upper, upperSquared, tolerance;
    input Boolean discreteGeometry;
    output Real state[6] "Support difference, upper bounds and convergence";
  protected
    Real newUpper;
  algorithm
    state[1:3] := first - second;
    newUpper := projection(projectionPoint, state[1:3])/lower;
    if newUpper < upper then
      state[4] := newUpper;
      state[5] := newUpper*newUpper;
    else
      state[4] := upper;
      state[5] := upperSquared;
    end if;
    state[6] := if state[4] - lower < (if discreteGeometry then 1e-7 else tolerance) then 1 else 0;
  end epaUpdateBounds;

  function epaFaceVisible
    input Real projectionPoint[3], vertex[3], squaredDepth;
    output Real visible;
  algorithm
    visible := if projection(projectionPoint, vertex) - squaredDepth > 1e-10 then 1 else 0;
  end epaFaceVisible;

  function epaFaceWithinBounds
    input Real squaredDepth, bounds[2] "Lower and upper squared bounds";
    output Real withinBounds;
  algorithm
    withinBounds := if squaredDepth >= bounds[1] and squaredDepth <= bounds[2] then 1 else 0;
  end epaFaceWithinBounds;

  function epaWitnessNeedsFace
    input Real coordinates[3];
    output Real needsFace;
  algorithm
    needsFace := if min(min(coordinates[1], coordinates[2]), coordinates[3]) < -1e-3 then 1 else 0;
  end epaWitnessNeedsFace;

  function epaWitnessRay
    input Real first[3], second[3], third[3], direction[3];
    output Real state[4] "Ray barycentric coordinates and acceptance flag";
  protected
    Real normal[3], cofactors[3], total, coordinates[3];
  algorithm
    normal := projectedCross(second, third);
    cofactors := {projection(normal, direction), projection(projectedCross(third, first), direction),
      projection(projectedCross(first, second), direction)};
    total := (cofactors[1] + cofactors[2]) + cofactors[3];
    state := zeros(4);
    if sameSign(projection(first, normal), total) then
      coordinates := cofactors/total;
      state[1:3] := coordinates;
      state[4] := if min(min(coordinates[1], coordinates[2]), coordinates[3]) >= -1e-3 then 1 else 0;
    end if;
  end epaWitnessRay;

  function epaWitnessResult
    input Real vertices[6, 3] "Paired geom vertices in face order";
    input Real weights[3], squaredDepth;
    output Real result[7] "Two witness points and the signed penetration distance";
  algorithm
    for axis in 1:3 loop
      result[axis] := projection(weights, {vertices[1, axis], vertices[3, axis], vertices[5, axis]});
      result[axis + 3] := projection(weights, {vertices[2, axis], vertices[4, axis], vertices[6, axis]});
    end for;
    result[7] := 0 - sqrt(squaredDepth);
  end epaWitnessResult;

  function manifoldFeatureOrder
    input Integer first, second, third;
    output Real signedCount "The absolute value is the feature dimension. Negative replaces the second vertex";
  algorithm
    if first == second then
      signedCount := if first == third then -1 else -2;
    else
      signedCount := if first == third or second == third then 2 else 3;
    end if;
  end manifoldFeatureOrder;

  function manifoldTolerances
    input Real direction[3];
    output Real limits[2] "Direction tolerance and face pair limit";
  algorithm
    limits := {sin(0.0889)*sqrt(projection(direction, direction)), -cos(0.0889)};
  end manifoldTolerances;

  function manifoldEdgeAligned
    input Real directions[2, 3] "Edge direction and candidate face normal";
    output Real aligned;
  algorithm
    aligned := if abs(projection(directions[1,:], directions[2,:])) < sin(0.0889) then 1 else 0;
  end manifoldEdgeAligned;

  function manifoldRotateNormal
    input Real rotation[3, 3], vector[3];
    input Integer roundX "Bit per output component that rounds the X product first";
    output Real rotated[3];
  protected
    constant Integer bit[3] = {1, 2, 4};
    Real xy;
  algorithm
    for row in 1:3 loop
      xy := if mod(div(roundX, bit[row]), 2) == 1 then
        fusedMultiplyAdd(rotation[row, 2], vector[2], rotation[row, 1]*vector[1])
        else fusedMultiplyAdd(rotation[row, 1], vector[1], rotation[row, 2]*vector[2]);
      rotated[row] := fusedMultiplyAdd(rotation[row, 3], vector[3], xy);
    end for;
  end manifoldRotateNormal;

  function manifoldRotateBoxEdge
    input Real rotation[3, 3], vector[3];
    input Integer roundX, splitXY, splitZ "Per-component masks from the box edge transform";
    output Real rotated[3];
  protected
    constant Integer bit[3] = {1, 2, 4};
    Real xProduct, yProduct, xy;
  algorithm
    for row in 1:3 loop
      xProduct := rotation[row, 1]*vector[1];
      yProduct := rotation[row, 2]*vector[2];
      if mod(div(splitXY, bit[row]), 2) == 1 then
        xy := fusedMultiplyAdd(1, yProduct, xProduct);
      elseif mod(div(roundX, bit[row]), 2) == 1 then
        xy := fusedMultiplyAdd(rotation[row, 2], vector[2], xProduct);
      else
        xy := fusedMultiplyAdd(rotation[row, 1], vector[1], yProduct);
      end if;
      rotated[row] := if mod(div(splitZ, bit[row]), 2) == 1 then
        fusedMultiplyAdd(1, rotation[row, 3]*vector[3], xy)
        else fusedMultiplyAdd(rotation[row, 3], vector[3], xy);
    end for;
  end manifoldRotateBoxEdge;

  function manifoldFaceVertex
    input Real rotation[3, 3], vertex[3], origin[3];
    input Boolean roundFirstComponentX;
    output Real point[3];
  algorithm
    // The deployed box-box entry rounds X for the first component of both faces.
    point := manifoldRotateNormal(rotation, vertex, if roundFirstComponentX then 1 else 0) + origin;
  end manifoldFaceVertex;

  function manifoldUnitDirection
    input Real direction[3];
    input Boolean roundX;
    output Real unitDirection[3];
  protected
    Real squaredLength, length;
  algorithm
    squaredLength := if roundX then fusedMultiplyAdd(direction[3], direction[3],
      fusedMultiplyAdd(direction[2], direction[2], direction[1]*direction[1]))
      else projection(direction, direction);
    length := sqrt(squaredLength);
    unitDirection := if length > 0 then direction/length else zeros(3);
  end manifoldUnitDirection;

  function manifoldBoxNormalFallback
    input Real rotation[3, 3], direction[3];
    output Real normalAndIndex[4];
  protected
    constant Real axisNormals[6, 3] = [1,0,0; -1,0,0; 0,1,0; 0,-1,0; 0,0,1; 0,0,-1];
    Real local[3];
  algorithm
    local := manifoldUnitDirection(localDirection(rotation, direction, true), true);
    normalAndIndex := {0, 0, 0, -1};
    for face in 1:6 loop
      if normalAndIndex[4] < 0 and projection(local, axisNormals[face,:]) > cos(0.0889) then
        normalAndIndex[1:3] := manifoldRotateNormal(rotation, axisNormals[face,:], 0);
        normalAndIndex[4] := face - 1;
      end if;
    end for;
  end manifoldBoxNormalFallback;

  function manifoldCapsuleEdge
    input Real axis[3], origin[3], witness[3], halfLength;
    output Real endpoints[2, 3];
  protected
    Real projectionLength;
  algorithm
    projectionLength := projection(witness - origin, axis);
    for component in 1:3 loop
      endpoints[1,component] := fusedMultiplyAdd(axis[component], -projectionLength - halfLength, witness[component]);
      endpoints[2,component] := fusedMultiplyAdd(axis[component], -projectionLength + halfLength, witness[component]);
    end for;
  end manifoldCapsuleEdge;

  function manifoldBoxVertex
    input Integer vertex;
    input Real extent[3];
    output Real point[3];
  protected
    constant Integer coordinateBit[3] = {1, 2, 4};
  algorithm
    for axis in 1:3 loop
      point[axis] := if mod(div(vertex, coordinateBit[axis]), 2) == 0 then -extent[axis] else extent[axis];
    end for;
  end manifoldBoxVertex;

  function manifoldBoxSharedSigns
    input Integer indices[3], dimension;
    output Real signs[3];
  protected
    Real first[3], second[3], third[3];
  algorithm
    first := manifoldBoxVertex(indices[1], ones(3));
    second := manifoldBoxVertex(indices[2], ones(3));
    third := manifoldBoxVertex(indices[3], ones(3));
    for axis in 1:3 loop
      signs[axis] := if (dimension < 2 or first[axis] == second[axis])
        and (dimension < 3 or first[axis] == third[axis]) then first[axis] else 0;
    end for;
  end manifoldBoxSharedSigns;

  function manifoldEdgeTrials
    input Integer counts[4] "Feature dimensions followed by face normal counts";
    input Boolean boxPair;
    output Real plan[4] "Trial count, second geometry first, and eligibility of each geometry";
  algorithm
    plan[1] := if boxPair then 1 else 2;
    plan[3] := if counts[1] < 3 and counts[4] > 0 then 1 else 0;
    plan[4] := if counts[2] < 3 and counts[3] > 0 then 1 else 0;
    plan[2] := if (counts[2] < counts[1] or counts[4] == 0) and plan[4] <> 0 then 1 else 0;
  end manifoldEdgeTrials;

  function manifoldUninflatedMargins
    input Real margins[2];
    input Boolean capsule[2];
    output Real uninflated[3];
  algorithm
    for side in 1:2 loop
      uninflated[side] := if capsule[side] then 0 else 0.5*margins[side];
    end for;
    uninflated[3] := uninflated[1] + uninflated[2];
  end manifoldUninflatedMargins;

  function manifoldBoxFace
    input Real rotation[3, 3], origin[3], extent[3];
    input Integer face "Zero-based Warp face index";
    input Boolean boxPair;
    output Real points[4, 3];
  protected
    constant Integer corners[6, 4] = [7,3,1,5; 2,6,4,0; 2,3,7,6; 4,5,1,0; 6,7,5,4; 3,2,0,1];
    Real localPoint[3];
  algorithm
    points := zeros(4, 3);
    if face >= 0 and face < 6 then
      for corner in 1:4 loop
        localPoint := manifoldBoxVertex(corners[face + 1, corner], extent);
        points[corner,:] := manifoldFaceVertex(rotation, localPoint, origin, boxPair);
      end for;
    end if;
  end manifoldBoxFace;

  function manifoldAdjustMargins
    input Real first[3], second[3], normal[3], distance;
    input Real margin1, margin2, margin;
    output Real result[7] "Two corrected witnesses and the signed distance";
  algorithm
    for axis in 1:3 loop
      result[axis] := if margin1 <> 0 then fusedMultiplyAdd(1, margin1*normal[axis], first[axis]) else first[axis];
      result[axis + 3] := if margin2 <> 0 then fusedMultiplyAdd(-1, margin2*normal[axis], second[axis]) else second[axis];
    end for;
    result[7] := if margin1 <> 0 or margin2 <> 0 then distance - margin else distance;
  end manifoldAdjustMargins;

  function clipPlane
    input Real first[3], second[3], faceNormal[3];
    output Real plane[4] "Clipping normal followed by plane offset";
  protected
    Real clippingNormal[3];
  algorithm
    // The translate and subtract in Warp round separately before the cross product.
    clippingNormal := projectedCross(second - first, (first + faceNormal) - first);
    plane[1:3] := clippingNormal;
    plane[4] := projection(clippingNormal, first);
  end clipPlane;

  function clipEdge
    input Real anchor[3], normal[3], first[3], second[3], offset;
    output Real state[5] "Intersection, emit-intersection flag and emit-second flag";
  protected
    Boolean insideFirst, insideSecond;
    Real delta[3], denominator, fraction;
  algorithm
    insideFirst := projection(first - anchor, normal) > -1e-10;
    insideSecond := projection(second - anchor, normal) > -1e-10;
    state := zeros(5);
    state[5] := if insideSecond then 1 else 0;
    if insideFirst <> insideSecond then
      delta := second - first;
      denominator := projection(normal, delta);
      if abs(denominator) >= 1e-10 then
        fraction := (offset - projection(normal, first))/denominator;
        if fraction > -3e-7 and fraction < 1.0000003 then
          fraction := min(1, max(fraction, 0));
          for axis in 1:3 loop
            state[axis] := fusedMultiplyAdd(fraction, delta[axis], first[axis]);
          end for;
          state[4] := 1;
        end if;
      end if;
    end if;
  end clipEdge;

  function clipWithinMargin
    input Real point[3], anchor[3], normal[3], margin;
    output Real keep;
  algorithm
    keep := if projection(point - anchor, normal) <= margin then 1 else 0;
  end clipWithinMargin;

  function clipWitness
    input Real vertex[3], anchor[3], normal[3], direction[3];
    output Real contact[7] "Witness on each face followed by their signed distance";
  protected
    Real first[3], displacement, distance;
  algorithm
    displacement := projection(vertex - anchor, normal);
    for axis in 1:3 loop
      first[axis] := fusedMultiplyAdd(-displacement, normal[axis], vertex[axis]);
    end for;
    distance := projection(first - vertex, direction);
    contact[1:3] := first;
    for axis in 1:3 loop
      contact[axis + 3] := fusedMultiplyAdd(-distance, direction[axis], first[axis]);
    end for;
    contact[7] := distance;
  end clipWitness;

  function clipQuadArea
    input Real a[3], b[3], c[3], d[3];
    output Real area;
  protected
    Real normal[3];
  algorithm
    normal := projectedCross(a - c, b - d);
    area := 0.5*sqrt(projection(normal, normal));
  end clipQuadArea;

  function planeMinor
    input Real a[2], b[2], c[2];
    input Boolean contractFirstPair, contractTail;
    input Boolean contractMiddlePair = contractTail;
    output Real value;
  algorithm
    value := if contractFirstPair then fusedMultiplyAdd(b[1], c[2], -(b[2]*c[1]))
      else fusedMultiplyAdd(-1, b[2]*c[1], b[1]*c[2]);
    if contractMiddlePair then
      value := fusedMultiplyAdd(-a[1], c[2], value);
      value := fusedMultiplyAdd(a[2], c[1], value);
    else
      value := fusedMultiplyAdd(-1, a[1]*c[2], value);
      value := fusedMultiplyAdd(1, a[2]*c[1], value);
    end if;
    if contractTail then
      value := fusedMultiplyAdd(a[1], b[2], value);
      value := fusedMultiplyAdd(-a[2], b[1], value);
    else
      value := fusedMultiplyAdd(1, a[1]*b[2], value);
      value := fusedMultiplyAdd(-1, a[2]*b[1], value);
    end if;
  end planeMinor;

  function signedArea
    input Real origin[2], a[2], b[2];
    input Boolean contractFirstTerm, contractFourth, contractFifth;
    output Real value;
  algorithm
    value := if contractFirstTerm then fusedMultiplyAdd(origin[1], a[2], origin[2]*b[1])
      else fusedMultiplyAdd(origin[2], b[1], origin[1]*a[2]);
    value := fusedMultiplyAdd(1, a[1]*b[2], value);
    value := if contractFourth then fusedMultiplyAdd(-origin[1], b[2], value)
      else fusedMultiplyAdd(-1, origin[1]*b[2], value);
    value := if contractFifth then fusedMultiplyAdd(-origin[2], a[1], value)
      else fusedMultiplyAdd(-1, origin[2]*a[1], value);
    value := fusedMultiplyAdd(-1, b[1]*a[2], value);
  end signedArea;

  function triangleEdgeWeights
    input Real first[3], second[3];
    output Real edge[2], distanceSquared;
  protected
    Real point[3];
  algorithm
    edge := segmentWeights(first, second);
    for component in 1:3 loop
      point[component] := fusedMultiplyAdd(edge[1], first[component], edge[2]*second[component]);
    end for;
    distanceSquared := projection(point, point);
  end triangleEdgeWeights;

  function triangleWeights
    input Real a[3], b[3], c[3];
    input Integer face = 0 "One-based tetrahedron face, or zero for a triangle simplex";
    input Boolean capsuleWithoutRadius = false;
    output Real weights[3];
  protected
    Real projected[3], minorYZ, minorXZ, minorXY, cofactor[3], minorMax;
    Real planeA[2], planeB[2], planeC[2], planeOrigin[2], edge[2], distanceSquared, best;
    Boolean degenerate, firstTwoFaces, insetCapsuleFirstFace, useXZ, useXY, inside[3];
  algorithm
    (projected, degenerate) := planeProjection(a, b, c);
    if degenerate then
      edge := segmentWeights(a, b);
      weights := {edge[1], edge[2], 0};
    else
      // The pinned CUDA code shares rounded products with the surrounding tetrahedron
      // cofactors. Its first two face evaluations also use a different area contraction.
      firstTwoFaces := face == 1 or face == 2;
      insetCapsuleFirstFace := capsuleWithoutRadius and face == 1;
      minorYZ := planeMinor(a[2:3], b[2:3], c[2:3], face > 0 and face < 4, false, insetCapsuleFirstFace);
      minorXZ := planeMinor({a[1],a[3]}, {b[1],b[3]}, {c[1],c[3]}, true, not insetCapsuleFirstFace);
      minorXY := planeMinor(a[1:2], b[1:2], c[1:2],
        not (capsuleWithoutRadius and face >= 3), not insetCapsuleFirstFace);
      useXZ := abs(minorXZ) > abs(minorYZ);
      minorMax := if useXZ then minorXZ else minorYZ;
      useXY := abs(minorXY) > abs(minorMax);
      if useXY then
        minorMax := minorXY;
        planeA := a[1:2];
        planeB := b[1:2];
        planeC := c[1:2];
        planeOrigin := projected[1:2];
      elseif useXZ then
        planeA := {a[1],a[3]};
        planeB := {b[1],b[3]};
        planeC := {c[1],c[3]};
        planeOrigin := {projected[1],projected[3]};
      else
        planeA := a[2:3];
        planeB := b[2:3];
        planeC := c[2:3];
        planeOrigin := projected[2:3];
      end if;
      cofactor[1] := signedArea(planeOrigin, planeB, planeC, false, true, true);
      cofactor[2] := signedArea(planeOrigin, planeC, planeA, firstTwoFaces or (capsuleWithoutRadius and face == 0), true, true);
      cofactor[3] := signedArea(planeOrigin, planeA, planeB, false, false, not firstTwoFaces);
      inside := {sameSign(minorMax, cofactor[1]), sameSign(minorMax, cofactor[2]), sameSign(minorMax, cofactor[3])};
      if inside[1] and inside[2] and inside[3] then
        weights := cofactor/minorMax;
      else
        best := 1e30;
        weights := zeros(3);
        if not inside[1] then
          (edge, best) := triangleEdgeWeights(b, c);
          weights := {0, edge[1], edge[2]};
        end if;
        if not inside[2] then
          (edge, distanceSquared) := triangleEdgeWeights(a, c);
          if distanceSquared < best then
            best := distanceSquared;
            weights := {edge[1], 0, edge[2]};
          end if;
        end if;
        if not inside[3] then
          (edge, distanceSquared) := triangleEdgeWeights(a, b);
          if distanceSquared < best then
            weights := {edge[1], edge[2], 0};
          end if;
        end if;
      end if;
    end if;
  end triangleWeights;

  function tetrahedronWeights
    input Real vertices[4, 3];
    input Boolean capsuleWithoutRadius;
    output Real weights[4];
  protected
    constant Integer face[4, 3] = [2,3,4; 1,3,4; 1,2,4; 1,2,3];
    Real cofactor[4], determinant, faceWeights[3], point[3], distanceSquared, best;
    Real a[3], b[3], c[3], normal[3], faceVertices[4, 3];
    Boolean inside[4];
    Integer i, j, k;
  algorithm
    for f in 1:4 loop
      i := face[f, 1];
      j := face[f, 2];
      k := face[f, 3];
      if capsuleWithoutRadius then
        // In the captured capsule–mesh kernel the inset GJK path contracts
        // only the Z component of the first two cofactor cross products.
        b := vertices[j,:];
        c := vertices[k,:];
        normal[1] := fusedMultiplyAdd(-1, b[3]*c[2], b[2]*c[3]);
        normal[2] := fusedMultiplyAdd(-1, b[1]*c[3], b[3]*c[1]);
        normal[3] := if f <= 2 then fusedMultiplyAdd(b[1], c[2], -(b[2]*c[1]))
          else fusedMultiplyAdd(-1, b[2]*c[1], b[1]*c[2]);
        a := if f == 1 or f == 3 then -vertices[i,:] else vertices[i,:];
        cofactor[f] := projection(a, normal);
      else
        cofactor[f] := (if f == 1 or f == 3 then -1 else 1)
          *projection(vertices[i,:], projectedCross(vertices[j,:], vertices[k,:]));
      end if;
    end for;
    determinant := cofactor[1] + cofactor[2] + cofactor[3] + cofactor[4];
    for f in 1:4 loop
      inside[f] := sameSign(determinant, cofactor[f]);
    end for;
    if inside[1] and inside[2] and inside[3] and inside[4] then
      weights := cofactor/determinant;
    else
      best := 1e30;
      weights := zeros(4);
      faceVertices := zeros(4, 3);
      for f in 1:4 loop
        if not inside[f] then
          i := face[f, 1];
          j := face[f, 2];
          k := face[f, 3];
          a := vertices[i,:];
          b := vertices[j,:];
          c := vertices[k,:];
          faceWeights := triangleWeights(a, b, c, f, capsuleWithoutRadius);
          faceVertices[1,:] := a;
          faceVertices[2,:] := b;
          faceVertices[3,:] := c;
          point := vertexSum(3, {faceWeights[1],faceWeights[2],faceWeights[3],0}, faceVertices);
          distanceSquared := projection(point, point);
          if f == 1 or distanceSquared < best then
            best := distanceSquared;
            weights := zeros(4);
            weights[i] := faceWeights[1];
            weights[j] := faceWeights[2];
            weights[k] := faceWeights[3];
          end if;
        end if;
      end for;
    end if;
  end tetrahedronWeights;

  function simplexWeights
    input Integer count;
    input Real vertices[4, 3];
    input Boolean capsuleWithoutRadius = false;
    output Real weights[4];
  algorithm
    weights := {1, 0, 0, 0};
    if count == 4 then
      weights := tetrahedronWeights(vertices, capsuleWithoutRadius);
    elseif count == 3 then
      weights[1:3] := triangleWeights(vertices[1,:], vertices[2,:], vertices[3,:], 0, capsuleWithoutRadius);
    elseif count == 2 then
      weights[1:2] := segmentWeights(vertices[1,:], vertices[2,:]);
    end if;
  end simplexWeights;

  function affineArea
    input Real origin[2], a[2], b[2];
    input Boolean contractFifth;
    output Real value;
  algorithm
    value := fusedMultiplyAdd(origin[1], a[2], origin[2]*b[1]);
    value := fusedMultiplyAdd(a[1], b[2], value);
    value := fusedMultiplyAdd(-origin[1], b[2], value);
    value := if contractFifth then fusedMultiplyAdd(-origin[2], a[1], value)
      else fusedMultiplyAdd(-1, origin[2]*a[1], value);
    value := fusedMultiplyAdd(-b[1], a[2], value);
  end affineArea;

  function triangleAffine
    input Real a[3], b[3], c[3], point[3];
    output Real weights[3];
  protected
    constant Integer pair[3, 2] = [2,3; 1,3; 1,2];
    Real minor[3], origin[2], projectedA[2], projectedB[2], projectedC[2];
    Integer axis, i, j;
  algorithm
    for k in 1:3 loop
      i := pair[k, 1];
      j := pair[k, 2];
      minor[k] := planeMinor({a[i],a[j]}, {b[i],b[j]}, {c[i],c[j]}, true, true);
    end for;
    axis := 1;
    for k in 2:3 loop
      if abs(minor[k]) > abs(minor[axis]) then
        axis := k;
      end if;
    end for;
    i := pair[axis, 1];
    j := pair[axis, 2];
    origin := {point[i],point[j]};
    projectedA := {a[i],a[j]};
    projectedB := {b[i],b[j]};
    projectedC := {c[i],c[j]};
    weights := {affineArea(origin, projectedB, projectedC, true),
      affineArea(origin, projectedC, projectedA, false),
      affineArea(origin, projectedA, projectedB, false)}/minor[axis];
  end triangleAffine;

  input Real rotation[3, 3] = identity(3), direction[3] = {1, 0, 0}, localPoint[3] = zeros(3);
  input Real origin[3] = zeros(3), extent[3] = ones(3), radius = 1, halfLength = 0.5, margin = 0;
  input Integer count = 4;
  input Real vertices[4, 3] = zeros(4, 3), weights[4] = {1, 0, 0, 0};
  output Real dot = projection(localPoint, direction);
  output Real local = sum(localDirection(rotation, direction, true));
  output Real sphere[3] = sphereSupport(origin, direction, radius, margin);
  output Real capsule[3] = capsuleLocalSupport(direction, radius, halfLength);
  output Real box[4] = boxLocalSupport(extent, direction);
  output Real world[3] = worldSupport(rotation, localPoint, origin, direction, margin);
  output Real simplex[4] = simplexWeights(count, vertices);
  output Real search[6] = gjkSearchDirection(direction, sqrt(projection(direction, direction)), vertices, count, true);
  output Real gjkInitial[6] = gjkInitialState(origin, localPoint, radius, false);
  output Real gjkStop = gjkStalled(radius, halfLength, margin, count);
  output Real gjkSupport[4] = gjkSupportDecision(direction, origin, localPoint, margin, extent[1], radius, count);
  output Real gjkNorms[2] = gjkAdvance(direction, radius, count);
  output Real gjkWitness[3] = gjkWitnessDirection(direction, radius);
  output Real gjkSeparated = gjkWitnessSeparation(direction, origin, localPoint);
  output Real gjkFinalDistance = gjkDistance(radius, count, false);
  output Real ccdDiscrete = ccdDiscretePair({count, 7}, {margin, radius});
  output Real ccdShrunk[6] = ccdShrinkGeometry({count, 7}, {radius, halfLength}, {margin, extent[1]});
  output Real ccdCutoff[3] = ccdShrinkCutoff(radius, {margin, halfLength});
  output Real ccdGjkNext = ccdGjkDecision(radius, margin, count, false, true);
  output Real ccdInflation[7] = ccdInflatedContact(origin, localPoint, radius, {margin, halfLength});
  output Real ccdEpaResult[3] = ccdEpaContact(radius, count, {count, 7});
  output Real ccdManifold = ccdDirectManifold(radius, margin, count, false);
  output Real ccdFrame[3, 3] = ccdContactFrame(direction);
  output Real ccdPosition[4] = ccdContactPosition(origin, localPoint, direction, radius, margin);
  output Real ccdPairFriction[5] = ccdFrictionFloor({radius, halfLength, margin, extent[1], extent[2]});
  output Real ccdMaterial[14] = ccdGeometryMaterial({count, 0}, {3, 4}, rotation[1:2,:], rotation[1:2,1:2],
    [radius, halfLength, margin, 0, 1; extent[1], extent[2], extent[3], 1, 0], {radius, margin});
  output Real ccdWrite[4] = ccdPublication(radius, margin, halfLength, extent[1], count, {-1, count});
  output Real ccdGeomRotation[3, 3] = ccdGeometryRotation(weights, count > 0);
  output Real ccdPairMargin[2] = ccdPairMarginGap({margin, halfLength}, {radius, extent[1]});
  output Real ccdOriginShift[4] = ccdPairOrigin(origin, localPoint, margin, count);
  output Real ccdPairSeparation[2] = ccdPairDistance(radius, margin, halfLength, count);
  output Real witness[3] = vertexSum(count, weights, vertices);
  output Real affine[3] = triangleAffine(vertices[1,:], vertices[2,:], vertices[3,:], localPoint);
  output Real epaFace[5] = epaFaceGeometry(vertices[1,:], vertices[2,:], vertices[3,:], localPoint);
  output Real epaSeedCenterValue[3] = epaSeedCenter(vertices, count);
  output Real epaSeedFace[6, 3] = epaSeedFaces(count);
  output Real epaSeedFaceChoice[2] = epaTetraFaceChoice(radius, halfLength, count);
  output Real epaSeedStatus = epaTetraStatus(vertices, radius);
  output Real epaSegmentDirections[3, 3] = epaSeedSegmentDirections(vertices[1,:], vertices[2,:]);
  output Real epaSegmentStatus = epaSeedSegmentStatus([vertices; vertices[1:1,:]]);
  output Real epaTriangleNormal[4] = epaSeedTriangleNormal(vertices[1:3,:]);
  output Real epaTriangleStatus = epaSeedTriangleStatus([vertices; vertices[1:1,:]], radius);
  output Real epaBoundaryStatus = epaSeedBoundaryStatus(radius, count, count);
  output Real epaRebuiltSimplex[3, 3] = epaRebuildSimplex(vertices[1:3,:], rotation);
  output Real epaSeedSimplexFace[5] = epaSimplexFace(count);
  output Real epaDirection[4] = epaSearchDirection(direction, radius);
  output Real epaBounds[6] = epaUpdateBounds(direction, origin, localPoint, radius, extent[1], extent[2], margin, false);
  output Real epaVisible = epaFaceVisible(direction, localPoint, radius);
  output Real epaAdmissible = epaFaceWithinBounds(radius, extent[1:2]);
  output Real epaFindWitness = epaWitnessNeedsFace(weights[1:3]);
  output Real epaRay[4] = epaWitnessRay(vertices[1,:], vertices[2,:], vertices[3,:], direction);
  output Real epaWitness[7] = epaWitnessResult([vertices; vertices[1:2,:]], weights[1:3], radius);
  output Real featureOrder = manifoldFeatureOrder(count, count + 1, count + 2);
  output Real featureTolerances[2] = manifoldTolerances(direction);
  output Real featureEdgeAligned = manifoldEdgeAligned(vertices[1:2,:]);
  output Real faceVertex[3] = manifoldFaceVertex(rotation, localPoint, origin, false);
  output Real candidateNormal[3] = manifoldRotateNormal(rotation, localPoint, count);
  output Real boxEdgeRotation[3] = manifoldRotateBoxEdge(rotation, localPoint, count, count + 1, count + 2);
  output Real unitDirection[3] = manifoldUnitDirection(direction, true);
  output Real boxFallback[4] = manifoldBoxNormalFallback(rotation, direction);
  output Real capsuleEdge[2, 3] = manifoldCapsuleEdge(direction, origin, localPoint, halfLength);
  output Real candidateBoxVertex[3] = manifoldBoxVertex(count, extent);
  output Real candidateBoxSigns[3] = manifoldBoxSharedSigns({count, count + 1, count + 2}, count);
  output Real edgeTrials[4] = manifoldEdgeTrials({count, count, count, count}, false);
  output Real uninflatedMargins[3] = manifoldUninflatedMargins({margin, radius}, {false, false});
  output Real boxFace[4, 3] = manifoldBoxFace(rotation, origin, extent, count, false);
  output Real adjustedContact[7] = manifoldAdjustMargins(origin, localPoint, direction, radius, halfLength, extent[1], margin);
  output Real manifoldPlane[4] = clipPlane(vertices[1,:], vertices[2,:], direction);
  output Real manifoldEdge[5] = clipEdge(vertices[1,:], direction, vertices[2,:], vertices[3,:], margin);
  output Real manifoldKeep = clipWithinMargin(localPoint, origin, direction, margin);
  output Real manifoldWitness[7] = clipWitness(localPoint, origin, vertices[1,:], direction);
  output Real manifoldArea = clipQuadArea(vertices[1,:], vertices[2,:], vertices[3,:], vertices[4,:]);
end Agibot089ConvexSupport;
