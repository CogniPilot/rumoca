// SPDX-License-Identifier: Apache-2.0
// EPA seeding, horizon expansion and witnesses adapted from MuJoCo Warp
// 4.1.0, collision_gjk.py and collision_convex.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089ConvexEpa "Recover the contact witnesses and feature triangle from a native GJK result"
  import C = Agibot089ConvexSupport;
  import G = Agibot089ConvexGjk;
  constant Integer maxVertices = 143;
  constant Integer supportSlots = 18;
  constant Integer supportCount = 40 "Five initial vertices and one for each expansion";
  constant Integer maxFaces = 181 "Six initial faces plus the pinned five per iteration";
  constant Integer maxEdges = 24;

  function horizon
    input Integer edges[maxEdges,2], count, face[3];
    output Integer next[maxEdges+1,2] "Last row holds the number of edges or the overflow marker";
  protected
    Integer a, b, n, match;
  algorithm
    next := [edges; fill(0,1,2)];
    n := count;
    for k in 1:3 loop
      a := face[k];
      b := face[if k == 3 then 1 else k+1];
      match := 0;
      for edge in 1:maxEdges loop
        if edge > n then
          break;
        end if;
        if next[edge,1] == max(a,b) and next[edge,2] == min(a,b) then
          match := edge;
          break;
        end if;
      end for;
      if match > 0 then
        next[match,:] := next[n,:];
        n := n - 1;
      elseif n == maxEdges then
        n := -1;
        break;
      else
        n := n + 1;
        next[n,:] := {max(a,b),min(a,b)};
      end if;
    end for;
    next[maxEdges+1,1] := n;
  end horizon;

  function feature
    input Integer triangle[3];
    input Real vertices[supportCount,8] "First and second IDs followed by the two points";
    output Real values[24];
  algorithm
    for k in 1:3 loop
      for i in 1:8 loop
        values[8*(k-1)+i] := vertices[triangle[k],i];
      end for;
    end for;
  end feature;

  function witness
    input Integer selected, count, face[maxFaces,3], state[maxFaces];
    input Real point[supportCount,3], vertices[supportCount,8], geometry[maxFaces,4];
    output Real values[33] "Depth, left and right points, manifold face ID, contact count, and face vertices";
  protected
    Integer tri[3], candidate[3];
    Real normal[3], weights[3], ray[4], pairs[6,3], result[7];
  algorithm
    tri := face[selected,:];
    normal := geometry[selected,1:3];
    weights := C.triangleAffine(point[tri[1],:],point[tri[2],:],point[tri[3],:],normal);
    if C.epaWitnessNeedsFace(weights) <> 0 then
      for i in 1:maxFaces loop
        if i > count then
          break;
        end if;
        if i <> selected and state[i] <> -1 then
          candidate := face[i,:];
          ray := C.epaWitnessRay(point[candidate[1],:],point[candidate[2],:],point[candidate[3],:],normal);
          if ray[4] <> 0 then
            tri := candidate;
            weights := ray[1:3];
            break;
          end if;
        end if;
      end for;
    end if;
    for k in 1:3 loop
      pairs[2*k-1,:] := vertices[tri[k],3:5];
      pairs[2*k,:] := vertices[tri[k],6:8];
    end for;
    result := C.epaWitnessResult(pairs, weights, geometry[selected,4]);
    values[1] := result[7];
    values[2:7] := result[1:6];
    values[8] := selected-1;
    values[9] := 1;
    // The manifold always uses the originally selected face, even if a
    // coplanar triangle provided more accurate witness coordinates.
    values[10:33] := feature(face[selected,:],vertices);
  end witness;

  function expandSeed
    input Integer kinds[2];
    input Real tolerance, marginGap[2], firstPosition[3], secondPosition[3];
    input Real firstOrientation[4], secondOrientation[4], firstSize[3], secondSize[3];
    input Real firstVertices[maxVertices,3], secondVertices[maxVertices,3];
    input Real firstGraph[maxVertices,supportSlots,4], secondGraph[maxVertices,supportSlots,4];
    input Real phase[65];
    input Integer initialCount;
    output Real values[33];
  protected
    Integer count, nvert, nface, nvalid, selected, prior, nearestFace, cache[2], triangle[3], source;
    Integer faces[maxFaces,3], state[maxFaces] "1 valid, 0 outside bounds, -1 deleted";
    Integer edges[maxEdges,2], next[maxEdges+1,2], nedge;
    Real vertices[supportCount,8], point[supportCount,3], geometry[maxFaces,4];
    Real placement[4], firstRotation[3,3], secondRotation[3,3];
    Real seedFaces[6,3], center[3], direction[3,3], normal[4], left[5], right[5];
    Real first[4,3], second[4,3], replacement[3,8], choice[2], status, nearest, face[5];
    Real search[4], upper, upperSquared, lowerSquared, update[6], direct[5];
    Boolean isDiscrete, duplicate, removeFace;
  algorithm
    values := cat(1, phase[2:8], {-1.0,1.0}, zeros(24));
    placement := C.ccdPairOrigin(firstPosition, secondPosition, marginGap[2], -1);
    firstRotation := C.ccdGeometryRotation(firstOrientation, false);
    secondRotation := C.ccdGeometryRotation(secondOrientation, true);
    count := initialCount;
    vertices := zeros(supportCount,8);
    point := zeros(supportCount,3);
    for i in 1:4 loop
      vertices[i,1] := phase[21+i];
      vertices[i,2] := phase[25+i];
      for axis in 1:3 loop
        first[i,axis] := phase[38+3*i+axis];
        second[i,axis] := phase[50+3*i+axis];
        vertices[i,axis+2] := first[i,axis];
        vertices[i,axis+5] := second[i,axis];
        point[i,axis] := first[i,axis]-second[i,axis];
      end for;
    end for;
    if phase[1] == 0 then
      direct := C.epaSimplexFace(count);
      values[8] := direct[5];
      values[10:33] := feature({1,integer(direct[2])+1,integer(direct[3])+1},vertices);
      return;
    end if;
    isDiscrete := C.ccdDiscretePair(kinds,{marginGap[1],marginGap[1]}) <> 0;
    cache := {integer(phase[9]),integer(phase[10])};
    faces := fill(1,maxFaces,3);
    geometry := zeros(maxFaces,4);
    state := fill(1,maxFaces);
    nvert := 0;
    nface := 0;
    status := 0;
    center := zeros(3);
    triangle := fill(1,3);
    replacement := zeros(3,8);
    nearestFace := 1;
    // A boundary face of a segment or tetrahedron can seed a single
    // retry with the smaller triangle.
    for attempt in 1:2 loop
      status := 0;
      center := C.epaSeedCenter(point[1:4,:],count);
      nvert := if count == 4 then 4 else 5;
      nface := if count == 4 then 4 else 6;
      direction := zeros(3,3);
      if count == 2 then
        direction := C.epaSeedSegmentDirections(point[1,:],point[2,:]);
      elseif count == 3 then
        normal := C.epaSeedTriangleNormal(point[1:3,:]);
        if normal[4] <> 0 then
          status := 2;
          break;
        end if;
        direction[1,:] := -normal[1:3];
        direction[2,:] := normal[1:3];
      end if;
      for i in 1:3 loop
        if i+count > nvert then
          break;
        end if;
        left := G.supportPoint(kinds[1],direction[i,:],zeros(3),firstRotation,firstSize,marginGap[1],
          firstVertices,firstGraph,cache[1],kinds[1] == 6 and kinds[2] == 6);
        right := G.supportPoint(kinds[2],-direction[i,:],placement[1:3],secondRotation,secondSize,marginGap[1],
          secondVertices,secondGraph,cache[2],kinds[1] == 6 and kinds[2] == 6);
        vertices[count+i,:] := cat(1,{left[4],right[4]},left[1:3],right[1:3]);
        point[count+i,:] := left[1:3]-right[1:3];
      end for;
      if count == 3 then
        status := C.epaSeedTriangleStatus(point[1:5,:],phase[11]);
        if status <> 0 then
          break;
        end if;
      end if;
      seedFaces := C.epaSeedFaces(count);
      nearest := 0;
      nearestFace := 1;
      for i in 1:6 loop
        if i > nface then
          break;
        end if;
        for k in 1:3 loop
          triangle[k] := integer(seedFaces[i,k])+1;
        end for;
        faces[i,:] := triangle;
        face := C.epaFaceGeometry(point[triangle[1],:],point[triangle[2],:],point[triangle[3],:],center);
        geometry[i,:] := face[1:4];
        if count == 4 then
          choice := C.epaTetraFaceChoice(face[4],nearest,i-1);
          if choice[1] <> 0 then
            nearestFace := i;
            status := -1;
            break;
          elseif choice[2] <> 0 then
            nearestFace := i;
            nearest := face[4];
          end if;
        else
          status := C.epaSeedBoundaryStatus(face[4],count,i-1);
          if status <> 0 then
            nearestFace := i;
            break;
          end if;
        end if;
      end for;
      if status == 0 and count == 4 then
        status := C.epaTetraStatus(point[1:4,:],nearest);
      elseif status == 0 and count == 2 then
        status := C.epaSeedSegmentStatus(point[1:5,:]);
      end if;
      if status <> -1 then
        break;
      end if;
      for i in 1:3 loop
        source := faces[nearestFace,i];
        replacement[i,:] := vertices[source,:];
      end for;
      vertices[1:3,:] := replacement;
      point[1:3,:] := C.epaRebuildSimplex(replacement[:,3:5],replacement[:,6:8]);
      count := 3;
    end for;
    if status <> 0 then
      return;
    end if;
    selected := 0;
    nvalid := nface;
    upper := 1e30;
    upperSquared := 1e30;
    edges := fill(0,maxEdges,2);
    for iteration in 1:35 loop
      prior := selected;
      selected := 0;
      lowerSquared := 1e30;
      for i in 1:maxFaces loop
        if i > nface then
          break;
        end if;
        if state[i] == 1 and geometry[i,4] < lowerSquared then
          selected := i;
          lowerSquared := geometry[i,4];
        end if;
      end for;
      if selected == 0 or lowerSquared > upperSquared then
        selected := prior;
        break;
      elseif lowerSquared <= 0 then
        break;
      end if;
      search := C.epaSearchDirection(geometry[selected,1:3],lowerSquared);
      left := G.supportPoint(kinds[1],search[2:4],zeros(3),firstRotation,firstSize,marginGap[1],
        firstVertices,firstGraph,cache[1],kinds[1] == 6 and kinds[2] == 6);
      right := G.supportPoint(kinds[2],-search[2:4],placement[1:3],secondRotation,secondSize,marginGap[1],
        secondVertices,secondGraph,cache[2],kinds[1] == 6 and kinds[2] == 6);
      cache := {integer(left[5]),integer(right[5])};
      nvert := nvert+1;
      vertices[nvert,:] := cat(1,{left[4],right[4]},left[1:3],right[1:3]);
      update := C.epaUpdateBounds(geometry[selected,1:3],left[1:3],right[1:3],search[1],
        upper,upperSquared,tolerance,isDiscrete);
      point[nvert,:] := update[1:3];
      upper := update[4];
      upperSquared := update[5];
      duplicate := false;
      if isDiscrete then
        for vertex in 1:supportCount loop
          if vertex == nvert then
            break;
          end if;
          if vertices[vertex,1] == left[4] and vertices[vertex,2] == right[4] then
            duplicate := true;
            break;
          end if;
        end for;
      end if;
      if update[6] <> 0 or duplicate then
        break;
      end if;
      nedge := 0;
      for step in 0:maxFaces loop
        if step > nface then
          break;
        end if;
        source := if step == 0 then selected else step;
        removeFace := step == 0 or (state[source] <> -1 and
          C.epaFaceVisible(geometry[source,1:3],point[nvert,:],geometry[source,4]) <> 0);
        if removeFace then
          nvalid := nvalid-state[source];
          state[source] := -1;
          next := horizon(edges,nedge,faces[source,:]);
          nedge := next[maxEdges+1,1];
          if nedge < 0 then
            selected := 0;
            break;
          end if;
          edges := next[1:maxEdges,:];
        end if;
      end for;
      for edge in 1:maxEdges loop
        if edge > nedge then
          break;
        end if;
        triangle := {nvert,edges[edge,1],edges[edge,2]};
        face := C.epaFaceGeometry(point[triangle[1],:],point[triangle[2],:],point[triangle[3],:],center);
        if nface == maxFaces or face[4] == 0 then
          selected := 0;
          break;
        end if;
        nface := nface+1;
        faces[nface,:] := triangle;
        geometry[nface,:] := face[1:4];
        state[nface] := integer(C.epaFaceWithinBounds(face[4],{lowerSquared,upperSquared}));
        nvalid := nvalid+state[nface];
      end for;
      if nvalid == 0 or selected == 0 then
        break;
      end if;
    end for;
    if selected > 0 then
      values := witness(selected,nface,faces,state,point,vertices,geometry);
      if not C.ccdMultipleContacts(kinds) then
        values[8] := -1;
        values[10:33] := zeros(24);
      end if;
    else
      values := zeros(33);
      values[1] := 1e30;
      values[8] := -1;
    end if;
  end expandSeed;

  function epaPhase
    input Integer kinds[2];
    input Real tolerance, firstMarginGap[2], secondMarginGap[2], firstPosition[3], secondPosition[3];
    input Real firstOrientation[4], secondOrientation[4], firstSize[3], secondSize[3];
    input Real firstVertices[maxVertices,3], secondVertices[maxVertices,3];
    input Real firstGraph[maxVertices,supportSlots,4], secondGraph[maxVertices,supportSlots,4];
    input Real phase[65];
    output Real values[33];
  protected
    Real marginGap[2], separation[2];
    Integer count;
    Boolean needsSeed;
  algorithm
    // Only materialize the EPA vertex and face tables for pairs that need them.
    marginGap := C.ccdPairMarginGap(firstMarginGap, secondMarginGap);
    count := integer(phase[18]);
    needsSeed := phase[1] <> 0;
    if not needsSeed then
      separation := C.ccdPairDistance(phase[2],marginGap[1],marginGap[2],-1);
      needsSeed := separation[2] <> 0 and C.ccdMultipleContacts(kinds) and
        C.ccdDirectManifold(separation[1],marginGap[1],count,false) <> 0;
    end if;
    if needsSeed then
      values := expandSeed(kinds, tolerance, marginGap, firstPosition, secondPosition,
        firstOrientation, secondOrientation, firstSize, secondSize,
        firstVertices, secondVertices, firstGraph, secondGraph, phase, count);
    else
      values := cat(1, phase[2:8], {-1.0,1.0}, zeros(24));
    end if;
  end epaPhase;

  input Real firstVertices[maxVertices,3] = zeros(maxVertices,3), secondVertices[maxVertices,3] = zeros(maxVertices,3);
  input Real firstGraph[maxVertices,supportSlots,4] = zeros(maxVertices,supportSlots,4), secondGraph[maxVertices,supportSlots,4] = zeros(maxVertices,supportSlots,4);
  input Integer kinds[2] = {3,7};
  input Real tolerance = 1e-6, firstMarginGap[2] = zeros(2), secondMarginGap[2] = zeros(2);
  input Real firstPosition[3] = zeros(3), secondPosition[3] = ones(3);
  input Real firstOrientation[4] = {1,0,0,0}, secondOrientation[4] = {1,0,0,0};
  input Real firstSize[3] = ones(3), secondSize[3] = ones(3);
  output Real phase[65] = G.gjkPhase(kinds, tolerance, firstMarginGap, secondMarginGap, firstPosition, secondPosition,
    firstOrientation, secondOrientation, firstSize, secondSize, firstVertices, secondVertices, firstGraph, secondGraph);
  output Real penetration[33] = epaPhase(kinds, tolerance, firstMarginGap, secondMarginGap,
    firstPosition, secondPosition, firstOrientation, secondOrientation, firstSize, secondSize,
    firstVertices, secondVertices, firstGraph, secondGraph, phase);
end Agibot089ConvexEpa;
