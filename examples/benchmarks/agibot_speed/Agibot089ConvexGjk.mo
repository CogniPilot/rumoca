// SPDX-License-Identifier: Apache-2.0
// GJK and convex support traversal adapted from MuJoCo Warp 4.1.0,
// collision_gjk.py and collision_convex.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089ConvexGjk "Convex narrowphase through the EPA seed for SONIC 089"
  import C = Agibot089ConvexSupport;
  constant Integer maxVertices = 143;
  constant Integer supportSlots = 18 "The current vertex followed by up to 17 ordered neighbors";

  function meshSupport
    input Real direction[3], vertices[maxVertices,3];
    input Real graph[maxVertices,supportSlots,4] "XYZ and mesh ID for self, XYZ and graph ID for neighbors";
    input Integer cache;
    output Real support[5] "Local point, zero-based mesh vertex and graph vertex";
  protected
    Integer index, prior, id;
    Real best, distance, neighbor, selected;
  algorithm
    index := if cache >= 0 then cache else 0;
    best := C.projectComponents(direction, graph[index+1,1,1], graph[index+1,1,2], graph[index+1,1,3]);
    // A strict improvement cannot revisit a vertex. The graph bounds are
    // checked once on upload, preserving its original order for ties.
    for climb in 1:maxVertices loop
      prior := index;
      selected := prior;
      for edge in 2:supportSlots loop
        neighbor := graph[prior+1,edge,4];
        if neighbor < 0 then
          break;
        end if;
        distance := C.projectComponents(direction, graph[prior+1,edge,1], graph[prior+1,edge,2], graph[prior+1,edge,3]);
        if distance > best then
          selected := neighbor;
          best := distance;
        end if;
      end for;
      index := integer(selected);
      if index == prior then
        break;
      end if;
    end for;
    id := integer(graph[index+1,1,4]);
    support[1:3] := vertices[id+1,:];
    support[4] := id;
    support[5] := index;
  end meshSupport;

  function supportPoint
    input Integer kind;
    input Real direction[3], origin[3], rotation[3,3], extent[3], margin;
    input Real vertices[maxVertices,3];
    input Real graph[maxVertices,supportSlots,4];
    input Integer cache;
    input Boolean boxPair;
    output Real support[5] "Point in the pair frame, vertex and cache indices";
  protected
    Real local[3], point[3], box[4];
  algorithm
    support := {0,0,0,-1,-1};
    if kind == 2 then
      support[1:3] := C.sphereSupport(origin, direction, extent[1], margin);
    else
      // On rotated box faces a one-bit difference here can reverse a support sign.
      local := C.localDirection(rotation, direction, kind <> 6 or boxPair);
      if kind == 3 then
        point := C.capsuleLocalSupport(local, extent[1], extent[2]);
      elseif kind == 6 then
        box := C.boxLocalSupport(extent, local);
        point := box[1:3];
        support[4] := box[4];
      else
        support := meshSupport(local, vertices, graph, cache);
        point := support[1:3];
      end if;
      support[1:3] := C.worldSupport(rotation, point, origin, direction, margin);
    end if;
  end supportPoint;

  function gjk
    input Integer kinds[2], initialCache[2];
    input Real tolerance, cutoff, offset[3], firstRotation[3,3], secondRotation[3,3];
    input Real firstSize[3], secondSize[3], margins[2];
    input Real firstVertices[maxVertices,3], secondVertices[maxVertices,3];
    input Real firstGraph[maxVertices,supportSlots,4], secondGraph[maxVertices,supportSlots,4];
    output Real seed[55] "Distance, witnesses, count, separation, caches, vertex IDs and simplex matrices";
  protected
    Integer count, firstCache, secondCache;
    Boolean isDiscrete, separated, earlyCutoff, boxPair;
    Real startValues[6], closest[3], distance, previous, search[6], first[5], second[5];
    Real simplex[4,3], left[4,3], right[4,3], firstId[4], secondId[4];
    Real weights[4], decision[4], norms[2], direction[3];
  algorithm
    firstCache := initialCache[1];
    secondCache := initialCache[2];
    count := 0;
    isDiscrete := C.ccdDiscretePair(kinds, margins) <> 0;
    boxPair := kinds[1] == 6 and kinds[2] == 6;
    startValues := C.gjkInitialState(zeros(3), offset, tolerance, isDiscrete);
    closest := startValues[1:3];
    distance := startValues[4];
    previous := 0;
    simplex := zeros(4,3);
    left := zeros(4,3);
    right := zeros(4,3);
    firstId := zeros(4);
    secondId := zeros(4);
    weights := {1,0,0,0};
    earlyCutoff := false;
    for step in 0:34 loop
      if C.gjkStalled(distance, previous, startValues[6], count) <> 0 then
        break;
      end if;
      search := C.gjkSearchDirection(closest, distance, simplex, count, isDiscrete);
      first := supportPoint(kinds[1], -search[1:3], zeros(3), firstRotation, firstSize, margins[1],
        firstVertices, firstGraph, firstCache, boxPair);
      second := supportPoint(kinds[2], search[1:3], offset, secondRotation, secondSize, margins[2],
        secondVertices, secondGraph, secondCache, boxPair);
      left[count+1,:] := first[1:3];
      right[count+1,:] := second[1:3];
      firstId[count+1] := first[4];
      secondId[count+1] := second[4];
      firstCache := integer(first[5]);
      secondCache := integer(second[5]);
      decision := C.gjkSupportDecision(search[4:6], first[1:3], second[1:3], startValues[5],
        cutoff, distance, step);
      simplex[count+1,:] := decision[1:3];
      if decision[4] == 1 then
        break;
      elseif decision[4] == 2 then
        earlyCutoff := true;
        break;
      end if;
      weights := C.simplexWeights(count+1, simplex, kinds[1] == 3 and firstSize[1] == 0);
      count := 0;
      for vertex in 1:4 loop
        if weights[vertex] <> 0 then
          count := count + 1;
          simplex[count,:] := simplex[vertex,:];
          left[count,:] := left[vertex,:];
          right[count,:] := right[vertex,:];
          firstId[count] := firstId[vertex];
          secondId[count] := secondId[vertex];
          weights[count] := weights[vertex];
        end if;
      end for;
      if count == 0 then
        break;
      end if;
      closest := C.vertexSum(count, weights, simplex);
      norms := C.gjkAdvance(closest, distance, step);
      previous := norms[1];
      distance := norms[2];
      if count == 4 then
        break;
      end if;
    end for;
    // Build one result on each path. A cutoff needs only the sentinel and caches.
    if earlyCutoff then
      seed := cat(1, {1e30}, zeros(7), {1.0, firstCache, secondCache}, zeros(44));
    else
      seed := zeros(55);
      seed[2:4] := if count == 0 then zeros(3) else C.vertexSum(count, weights, left);
      seed[5:7] := if count == 0 then offset else C.vertexSum(count, weights, right);
      separated := false;
      if distance > 0 then
        direction := C.gjkWitnessDirection(closest, distance);
        first := supportPoint(kinds[1], -direction, zeros(3), firstRotation, firstSize, margins[1],
          firstVertices, firstGraph, firstCache, boxPair);
        second := supportPoint(kinds[2], direction, offset, secondRotation, secondSize, margins[2],
          secondVertices, secondGraph, secondCache, boxPair);
        separated := C.gjkWitnessSeparation(closest, first[1:3], second[1:3]) <> 0;
      end if;
      seed[1] := C.gjkDistance(distance, count, separated);
      seed[8] := count;
      seed[9] := if separated then 1 else 0;
      seed[10] := firstCache;
      seed[11] := secondCache;
      seed[12:15] := firstId;
      seed[16:19] := secondId;
      for i in 1:4 loop
        for axis in 1:3 loop
          seed[16 + 3*i + axis] := simplex[i,axis];
          seed[28 + 3*i + axis] := left[i,axis];
          seed[40 + 3*i + axis] := right[i,axis];
        end for;
      end for;
    end if;
  end gjk;

  function gjkPhase
    input Integer kinds[2];
    input Real tolerance, firstMarginGap[2], secondMarginGap[2], firstPosition[3], secondPosition[3];
    input Real firstOrientation[4], secondOrientation[4], firstSize[3], secondSize[3];
    input Real firstVertices[maxVertices,3], secondVertices[maxVertices,3];
    input Real firstGraph[maxVertices,supportSlots,4], secondGraph[maxVertices,supportSlots,4];
    output Real phase[65] "EPA flag, distance, witnesses, cached indices and EPA seed";
  protected
    Integer cache[2];
    Real marginGap[2], placement[4], firstRotation[3,3], secondRotation[3,3];
    Real margins[2], shrunk[6], cutoffs[3], seed[55], action, cutoff;
  algorithm
    marginGap := C.ccdPairMarginGap(firstMarginGap, secondMarginGap);
    placement := C.ccdPairOrigin(firstPosition, secondPosition, marginGap[2], -1);
    firstRotation := C.ccdGeometryRotation(firstOrientation, false);
    secondRotation := C.ccdGeometryRotation(secondOrientation, true);
    margins := {marginGap[1], marginGap[1]};
    shrunk := C.ccdShrinkGeometry(kinds, {firstSize[1], secondSize[1]}, margins);
    cutoffs := C.ccdShrinkCutoff(placement[4], shrunk[5:6]);
    seed := zeros(55);
    cache := {-1,-1};
    cutoff := placement[4];
    action := 2;
    if cutoffs[3] <> 0 then
      seed := gjk(kinds, cache, tolerance, cutoffs[1], placement[1:3], firstRotation, secondRotation,
        {shrunk[1],firstSize[2],firstSize[3]}, {shrunk[2],secondSize[2],secondSize[3]}, shrunk[3:4],
        firstVertices, secondVertices, firstGraph, secondGraph);
      action := C.ccdGjkDecision(seed[1], tolerance, integer(seed[8]), seed[9] <> 0, true);
      cache := {integer(seed[10]),integer(seed[11])};
      cutoff := cutoffs[2];
    end if;
    if action == 2 then
      seed := gjk(kinds, cache, tolerance, cutoff, placement[1:3], firstRotation, secondRotation,
        firstSize, secondSize, margins, firstVertices, secondVertices, firstGraph, secondGraph);
      action := C.ccdGjkDecision(seed[1], tolerance, integer(seed[8]), seed[9] <> 0, false);
    end if;
    if action == 1 then
      phase := cat(1, {0.0}, C.ccdInflatedContact(seed[2:4], seed[5:7], seed[1], shrunk[5:6]),
        seed[10:11], seed);
    elseif action == 3 then
      phase := cat(1, {1.0}, seed[1:7], seed[10:11], seed);
    else
      phase := cat(1, {0.0}, seed[1:7], seed[10:11], zeros(55));
    end if;
  end gjkPhase;

  input Real firstVertices[maxVertices,3] = zeros(maxVertices,3), secondVertices[maxVertices,3] = zeros(maxVertices,3);
  input Real firstGraph[maxVertices,supportSlots,4] = zeros(maxVertices,supportSlots,4), secondGraph[maxVertices,supportSlots,4] = zeros(maxVertices,supportSlots,4);
  input Integer kinds[2] = {3,7};
  input Real tolerance = 1e-6, firstMarginGap[2] = zeros(2), secondMarginGap[2] = zeros(2);
  input Real firstPosition[3] = zeros(3), secondPosition[3] = ones(3);
  input Real firstOrientation[4] = {1,0,0,0}, secondOrientation[4] = {1,0,0,0};
  input Real firstSize[3] = ones(3), secondSize[3] = ones(3);
  output Real phase[65] = gjkPhase(kinds, tolerance, firstMarginGap, secondMarginGap, firstPosition, secondPosition,
    firstOrientation, secondOrientation, firstSize, secondSize, firstVertices, secondVertices, firstGraph, secondGraph);
end Agibot089ConvexGjk;
