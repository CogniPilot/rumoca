// SPDX-License-Identifier: Apache-2.0
// Mesh, box and height-field pair branches adapted from MuJoCo Warp 3.8.1, collision_driver.py and collision_gjk.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model PollenConvex "Zero-margin, discrete convex CCD in world coordinates"
  import C = Agibot089ConvexSupport;
  constant Integer iterations = 50 "Guarded against the model option at load time";
  constant Integer vertexLimit = 5 + iterations;
  constant Integer edgeBase = 1024 "Each zero-based EPA vertex index fits in ten bits";
  constant Integer faceLimit = 6 + 5*iterations;
  constant Integer vertexBase = 64 "Strictly greater than vertexLimit";
  constant Integer vertexPlane = 4096 "Shift for the third vertex";
  constant Integer stateScale = 262144 "One past the vertex fields";
  constant Integer validScale = 524288 "A valid face has state code two";

  function overlaps "Sphere and oriented boxes, the mesh filters enabled by mask 11"
    input Real posA[3], posB[3], rotA[3,3], rotB[3,3], boundA[7], boundB[7];
    output Boolean keep;
  protected
    Real delta[3], centerA[3], centerB[3], normal[3], radiusA, radiusB, radius;
  algorithm
    delta := posB-posA;
    radius := boundA[1]+boundB[1];
    keep := C.projection(delta,delta) <= radius*radius;
    if not keep then
      return;
    end if;
    centerA := C.worldSupport(rotA,boundA[2:4],posA,zeros(3),0);
    centerB := C.worldSupport(rotB,boundB[2:4],posB,zeros(3),0);
    for axis in 1:6 loop
      if axis <= 3 then
        normal := rotA[:,axis];
      else
        normal := rotB[:,axis-3];
      end if;
      radiusA := 0;
      radiusB := 0;
      for j in 1:3 loop
        radiusA := radiusA+abs(boundA[4+j]*C.projection(rotA[:,j],normal));
        radiusB := radiusB+abs(boundB[4+j]*C.projection(rotB[:,j],normal));
      end for;
      if radiusA+radiusB < abs(C.projection(centerB,normal)-C.projection(centerA,normal)) then
        keep := false;
        break;
      end if;
    end for;
  end overlaps;

  function neighbor "Zero-based neighbor in the prescribed traversal, or -1 at row end"
    input Integer graph[:,:], row, slot;
    output Integer index;
  protected
    Integer cursor;
  algorithm
    if size(graph,2) == 1 then
      cursor := graph[row+1,1]+slot-1;
      if cursor >= graph[row+2,1] then
        index := -1;
      else
        index := graph[cursor,1];
      end if;
    else
      index := graph[row+1,slot];
    end if;
  end neighbor;

  function walk "Original compact vertex IDs and source tie order"
    input Real local[3], vertices[:,3];
    input Integer graph[:,:], cache;
    output Integer selected;
  protected
    Integer prior, index;
    Real best, value;
  algorithm
    best := -1e30;
    selected := max(0,cache);
    // The cached vertex is scored only when visited as a neighbor. Each
    // successful move strictly improves the score. Large hulls use a single
    // CSR column: one-based offsets followed by zero-based neighbor IDs.
    for pass in 1:(if size(graph,2) == 1 then size(vertices,1) else size(graph,1))+1 loop
      prior := selected;
      for slot in 1:(if size(graph,2) == 1 then size(graph,1) else size(graph,2)) loop
        index := neighbor(graph,prior,slot);
        if index < 0 then
          break;
        end if;
        value := C.projection(local,vertices[index+1,:]);
        if value > best then
          selected := index;
          best := value;
        end if;
      end for;
      if selected == prior then
        break;
      end if;
    end for;
  end walk;

  function supportCell "Cube-map address for a local direction or -1 outside the certified range"
    input Real local[3];
    output Integer slot;
  protected
    Integer axis, chart, x, y;
    Real scale;
  algorithm
    slot := -1;
    axis := if abs(local[2]) > abs(local[1]) then 2 else 1;
    if abs(local[3]) > abs(local[axis]) then
      axis := 3;
    end if;
    scale := abs(local[axis]);
    if scale >= 0.0000152587890625 and abs(local[1]) <= 65536 and
        abs(local[2]) <= 65536 and abs(local[3]) <= 65536 then
      chart := 2*(axis-1)+(if local[axis] < 0 then 1 else 0);
      x := min(4095,max(0,integer((local[mod(axis,3)+1]/scale+1)*2048)));
      y := min(4095,max(0,integer((local[mod(axis+1,3)+1]/scale+1)*2048)));
      slot := 4096*(4096*chart+y)+x;
    end if;
  end supportCell;

  function supportCode "One of four 15-bit dictionary indices, zero denotes fallback"
    input Integer tag, slot;
    output Integer code;
  protected
    Integer shift, base;
  algorithm
    shift := mod(slot,4);
    base := if shift == 0 then tag elseif shift == 1 then div(tag,32768)
      elseif shift == 2 then div(tag,1073741824) else div(tag,35184372088832);
    code := mod(base,32768);
  end supportCode;

  function certified "Return a zero-based ID only if a single possible stationary vertex remains"
    input Real local[3], vertices[:,3];
    input Integer certificate;
    output Integer index;
  protected
    Integer word, mask, ia, ib, ic, id, count;
    Real a, b, c, d;
    Boolean wa, wb, wc, wd;
  algorithm
    // The loader bounds the error of the same rounded score over the
    // entire direction cell. Only strict improvement on a mutual edge can
    // discard a remaining endpoint. See support.md for the proof.
    mask := mod(certificate,64);
    word := div(certificate,64);
    if word < 8192 then
      index := word-1;
    else
      ia := mod(word,8192);
      ib := mod(div(word,8192),8192);
      ic := mod(div(word,67108864),8192);
      id := div(word,549755813888);
      a := C.projectComponents(local,vertices[ia,1],vertices[ia,2],vertices[ia,3]);
      b := C.projectComponents(local,vertices[ib,1],vertices[ib,2],vertices[ib,3]);
      c := C.projectComponents(local,vertices[max(1,ic),1],vertices[max(1,ic),2],vertices[max(1,ic),3]);
      d := C.projectComponents(local,vertices[max(1,id),1],vertices[max(1,id),2],vertices[max(1,id),3]);
      wa := (mod(mask,2) == 0 or a >= b) and (mod(div(mask,2),2) == 0 or a >= c) and
        (mod(div(mask,8),2) == 0 or a >= d);
      wb := (mod(mask,2) == 0 or b >= a) and (mod(div(mask,4),2) == 0 or b >= c) and
        (mod(div(mask,16),2) == 0 or b >= d);
      wc := ic > 0 and (mod(div(mask,2),2) == 0 or c >= a) and
        (mod(div(mask,4),2) == 0 or c >= b) and (mask < 32 or c >= d);
      wd := id > 0 and (mod(div(mask,8),2) == 0 or d >= a) and
        (mod(div(mask,16),2) == 0 or d >= b) and (mask < 32 or d >= c);
      count := (if wa then 1 else 0)+(if wb then 1 else 0)+
        (if wc then 1 else 0)+(if wd then 1 else 0);
      index := if count <> 1 then -1 else (if wa then ia elseif wb then ib elseif wc then ic else id)-1;
    end if;
  end certified;

  function support "Resolve a certified unique stationary point or execute the source walk"
    input Real direction[3], position[3], rotation[3,3], vertices[:,3];
    input Integer graph[:,:], cache;
    output Real hit[4] "Zero-based graph index and world point";
  protected
    Integer selected, slot, code, coarse, row;
    Real local[3];
  algorithm
    local := C.localDirection(rotation,direction,true);
    selected := -1;
    // V11 stores four tags per word. See support.md for offsets and the
    // two 4 by 4 refinements. Only the last lookup scores vertices.
    if size(graph,2) == 1 and size(graph,1) == 235896 then
      slot := supportCell(local);
      if slot >= 0 then
        row := div(slot,4096);
        coarse := 256*div(row,16)+div(mod(slot,4096),16);
        code := supportCode(graph[35193+div(coarse,4),1],coarse);
        if code >= 24576 then
          code := supportCode(graph[166265+4*(code-24576)+mod(div(row,4),4),1],div(slot,4));
          if code >= 23552 then
            code := supportCode(graph[199033+4*(code-23552)+mod(row,4),1],slot);
          else
            code := code+6144;
          end if;
        end if;
        selected := certified(local,vertices,graph[133497+code,1]);
      end if;
    end if;
    if selected < 0 then
      selected := walk(local,vertices,graph,cache);
    end if;
    hit[1] := selected;
    hit[2:4] := C.worldSupport(rotation,vertices[selected+1,:],position,direction,0);
  end support;

  function prismSupport "Support point in the unrotated height-field frame"
    input Real direction[3], prism[:,3];
    output Real hit[4];
  protected
    Real best, value;
  algorithm
    best := -1e30;
    hit := {if direction[3] < 0 then -2.0 else -3.0,0,0,0};
    for i in 1:6 loop
      value := C.projection(prism[i,:],direction);
      if value > best then
        best := value;
        hit[2:4] := prism[i,:];
      end if;
    end for;
  end prismSupport;

  function boxSupport
    input Real direction[3], position[3], rotation[3,3], extent[3];
    output Real hit[4];
  protected
    Real corner[4];
  algorithm
    corner := C.boxLocalSupport(extent,C.localDirection(rotation,direction,true));
    hit[1] := corner[4];
    hit[2:4] := C.worldSupport(rotation,corner[1:3],position,direction,0);
  end boxSupport;

  // ccd verifies this shape before dispatch. An empty left graph lets the
  // compiler exclude the mesh walk from every height-field support query.
  function pairSupport
    input Real direction[3], posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Integer graphA[:,:], graphB[:,:], cache[2];
    input Integer kindA = 7;
    output Real vertex[8];
  protected
    Real left[4], right[4];
  algorithm
    if size(graphA,1) == 0 then
      left := prismSupport(direction,a);
    elseif kindA == 6 then
      left := boxSupport(direction,posA,rotA,a[1,:]);
    else
      left := support(direction,posA,rotA,a,graphA,cache[1]);
    end if;
    right := support(-direction,posB,rotB,b,graphB,cache[2]);
    vertex := cat(1,{left[1],right[1]},left[2:4],right[2:4]);
  end pairSupport;

  function gjk
    input Real posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Integer graphA[:,:], graphB[:,:];
    input Real tolerance;
    input Integer kindA = 7;
    output Real seed[5,8] "Four vertices followed by count, distance and optional prism witnesses";
  protected
    Real closest[3], delta[3], previous, squared, tol2, simplex[4,3], candidate[3], weights[4], vertex[8];
    Integer cache[2], count;
  algorithm
    seed := zeros(5,8);
    simplex := zeros(4,3);
    closest := posA-posB;
    previous := 1e30;
    tol2 := tolerance*tolerance;
    count := 0;
    weights := zeros(4);
    cache := {-1,-1};
    for step in 1:iterations loop
      squared := C.projection(closest,closest);
      if squared < tol2 or abs(previous-squared) < tol2 then
        break;
      end if;
      previous := squared;
      vertex := pairSupport(-closest/sqrt(squared),posA,posB,rotA,rotB,a,b,graphA,graphB,cache,kindA);
      cache := {integer(vertex[1]),integer(vertex[2])};
      seed[count+1,:] := vertex;
      simplex[count+1,:] := vertex[3:5]-vertex[6:8];
      if C.projection(closest,simplex[count+1,:]) > 0 then
        seed[5,2] := 1e30;
        return;
      end if;
      if C.projection(closest,closest-simplex[count+1,:]) < 0 then
        break;
      end if;
      weights := C.simplexWeights(count+1,simplex,false);
      count := 0;
      for i in 1:4 loop
        if weights[i] <> 0 then
          count := count+1;
          simplex[count,:] := simplex[i,:];
          seed[count,:] := seed[i,:];
          weights[count] := weights[i];
        end if;
      end for;
      if count < 1 then
        break;
      end if;
      candidate := C.vertexSum(count,weights,simplex);
      delta := candidate-closest;
      if abs(delta[1]) < 1e-15 and abs(delta[2]) < 1e-15 and abs(delta[3]) < 1e-15 then
        break;
      end if;
      closest := candidate;
      if count == 4 then
        break;
      end if;
    end for;
    seed[5,2] := sqrt(C.projection(closest,closest));
    if seed[5,2] <= tolerance and count >= 2 then
      seed[5,1] := count;
    end if;
    // The height-field selector also visits separated and boundary prisms.
    if size(graphA,1) == 0 then
      if count == 0 then
        seed[5,3:5] := posA;
        seed[5,6:8] := posB;
      else
        seed[5,3:5] := C.vertexSum(count,weights,seed[1:4,3:5]);
        seed[5,6:8] := C.vertexSum(count,weights,seed[1:4,6:8]);
      end if;
    end if;
  end gjk;

  function faceGeometry "The 3.8.1 projection uses reversed vertex order"
    input Real a[3], b[3], c[3];
    output Real face[4];
  protected
    Boolean degenerate;
    Real point[3];
  algorithm
    (point,degenerate) := C.planeProjection(c,b,a);
    face[1:3] := point;
    face[4] := if degenerate then 0 else C.projection(point,point);
  end faceGeometry;

  function polytope "A segment or tetrahedron can retry once with a boundary triangle"
    input Real seed[5,8], posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Integer graphA[:,:], graphB[:,:];
    input Integer kindA = 7;
    output Real seedHull[6,8] "Five support vertices then the successful simplex dimension";
  protected
    Integer count, nvert, nface, tri[3];
    Real point[5,3], direction[3,3], normal[3], face[4], faces[6,3], retry[3,8];
    Boolean boundary;
  algorithm
    seedHull := zeros(6,8);
    seedHull[1:4,:] := seed[1:4,:];
    count := integer(seed[5,1]);
    for attempt in 1:2 loop
      nvert := if count == 4 then 4 else 5;
      nface := if count == 4 then 4 else 6;
      point := seedHull[1:5,3:5]-seedHull[1:5,6:8];
      direction := zeros(3,3);
      if count == 2 then
        direction := C.epaSeedSegmentDirections(point[1,:],point[2,:]);
      elseif count == 3 then
        normal := C.projectedCross(point[2,:]-point[1,:],point[3,:]-point[1,:]);
        if sqrt(C.projection(normal,normal)) < 1e-15 then
          return;
        end if;
        direction[1,:] := -normal;
        direction[2,:] := normal;
      end if;
      for i in 1:3 loop
        if i+count > nvert then
          break;
        end if;
        seedHull[count+i,:] := pairSupport(direction[i,:],posA,posB,rotA,rotB,a,b,graphA,graphB,{-1,-1},kindA);
        point[count+i,:] := seedHull[count+i,3:5]-seedHull[count+i,6:8];
      end for;
      if count == 3 and C.epaSeedTriangleStatus(point,seed[5,2]) <> 0 then
        return;
      end if;
      faces := C.epaSeedFaces(count);
      boundary := false;
      tri := {1,1,1};
      for i in 1:6 loop
        if i > nface then
          break;
        end if;
        tri := {integer(faces[i,k])+1 for k in 1:3};
        face := faceGeometry(point[tri[1],:],point[tri[2],:],point[tri[3],:]);
        if face[4] < 1e-10 then
          boundary := true;
          break;
        end if;
      end for;
      if not boundary then
        if (count == 4 and not C.epaContainsOrigin(point[1:4,:])) or
          (count == 2 and C.epaSeedSegmentStatus(point) <> 0) then
          return;
        end if;
        seedHull[6,1] := count;
        return;
      end if;
      if count == 3 then
        return;
      end if;
      for k in 1:3 loop
        retry[k,:] := seedHull[tri[k],:];
      end for;
      seedHull[1:3,:] := retry;
      count := 3;
    end for;
  end polytope;

  function witness "Selected world-space face, without the later coplanar ray fallback"
    input Integer tri[3];
    input Real vertices[vertexLimit,8], points[vertexLimit,3], face[4];
    output Real penetration[33];
  protected
    Real weights[3], pairs[6,3], pair[7];
  algorithm
    weights := C.triangleAffine(points[tri[1],:],points[tri[2],:],points[tri[3],:],face[1:3]);
    penetration := zeros(33);
    for i in 1:3 loop
      pairs[2*i-1,:] := vertices[tri[i],3:5];
      pairs[2*i,:] := vertices[tri[i],6:8];
      penetration[2+8*i:9+8*i] := vertices[tri[i],:];
    end for;
    pair := C.epaWitnessResult(pairs,weights,face[4]);
    penetration[1] := pair[7];
    penetration[2:7] := pair[1:6];
    penetration[9] := 1;
  end witness;

  function prismWitness "Project a side contact onto the top of a height-field prism"
    input Real meshPoint[3], top[3,3], posB[3], rotB[3,3], b[:,3];
    input Integer graphB[:,:], cache;
    output Real result[7] "Signed depth and the two corrected witnesses";
  protected
    Real hit[4], left[3], right[3], weights[3], delta[3], anchor[3];
  algorithm
    hit := support(C.manifoldUnitDirection(meshPoint,false),posB,rotB,b,graphB,cache);
    right := hit[2:4];
    weights := C.triangleAffine(top[1,:],top[2,:],top[3,:],right);
    if weights[1] > 0 and weights[2] > 0 and weights[3] > 0 then
      for j in 1:3 loop
        left[j] := C.projection(weights,top[:,j]);
      end for;
    else
      anchor := if weights[1] > 0 then top[1,:] elseif weights[2] > 0 then top[2,:] else top[3,:];
      left := right-(right[3]-anchor[3])*{0.0,0.0,1.0};
    end if;
    delta := left-right;
    result := cat(1,{-sqrt(C.projection(delta,delta))},left,right);
  end prismWitness;

  function horizon "Warp 3.8.1 _add_edge and _get_edge maintain ordered undirected edges"
    input Integer edges[24], count, face[3];
    output Integer next[25] "Last slot holds the number of edges or the overflow marker";
  protected
    Integer a, b, n, match, key;
  algorithm
    next := cat(1,edges,{0});
    n := count;
    for k in 1:3 loop
      a := face[k];
      b := face[if k == 3 then 1 else k+1];
      // Canonicalize the endpoints before subtracting the Modelica index origin.
      key := edgeBase*(min(a,b)-1)+max(a,b)-1;
      match := 0;
      for edge in 1:24 loop
        if edge > n then
          break;
        end if;
        if next[edge] == key then
          match := edge;
          break;
        end if;
      end for;
      if match > 0 then
        next[match] := next[n];
        n := n - 1;
      elseif n == 24 then
        n := -1;
        break;
      else
        n := n + 1;
        next[n] := key;
      end if;
    end for;
    next[25] := n;
  end horizon;

  function faceWord "Three one-based six-bit vertex IDs and two bits of state"
    // Even the largest word is below 2^20. It is exact in the fifth binary32
    // column next to the four unmodified components from faceGeometry.
    input Integer tri[3], state "1 valid, 0 invalid, -1 deleted";
    output Integer word;
  algorithm
    word := tri[1]+vertexBase*(tri[2]+vertexBase*(tri[3]+vertexBase*(state+1)));
  end faceWord;

  function faceVertices
    input Integer word;
    output Integer tri[3];
  algorithm
    tri := {mod(word,vertexBase),mod(div(word,vertexBase),vertexBase),
      mod(div(word,vertexPlane),vertexBase)};
  end faceVertices;

protected
  function expand "Expand a hull with at least two vertices"
    // Keep the entry guard outside the loops. The geometry table then has a
    // single owner through every update, including an aborted expansion.
    input Real seedHull[6,8], posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Integer graphA[:,:], graphB[:,:];
    input Integer kindA = 7;
    output Real penetration[33];
  protected
    Integer count, nvert, nface, nvalid, cache[2], selected, prior, source, nedge, tri[3];
    Integer mark;
    Integer edges[24], next[25];
    Real vertices[vertexLimit,8], points[vertexLimit,3], geometry[faceLimit,5], seedFaces[6,3];
    Real lower2, upper, upper2, search[4], upperK, vertex[8], face[4];
    Boolean duplicate, exhausted;
  algorithm
    penetration := zeros(33);
    count := integer(seedHull[6,1]);
    vertices := zeros(vertexLimit,8);
    vertices[1:5,:] := seedHull[1:5,:];
    points := zeros(vertexLimit,3);
    points[1:5,:] := seedHull[1:5,3:5]-seedHull[1:5,6:8];
    nvert := if count == 4 then 4 else 5;
    nface := if count == 4 then 4 else 6;
    seedFaces := C.epaSeedFaces(count);
    geometry := zeros(faceLimit,5);
    for i in 1:6 loop
      if i > nface then
        break;
      end if;
      tri := {integer(seedFaces[i,k])+1 for k in 1:3};
      geometry[i,5] := faceWord(tri,1);
      geometry[i,1:4] := faceGeometry(points[tri[1],:],points[tri[2],:],points[tri[3],:]);
    end for;
    cache := {-1,-1};
    upper := 1e30;
    upper2 := 1e30;
    selected := 0;
    nvalid := nface;
    edges := fill(0,24);
    exhausted := false;
    for step in 1:iterations loop
      prior := selected;
      selected := 0;
      lower2 := 1e30;
      for i in 1:faceLimit loop
        if i > nface then
          break;
        end if;
        if geometry[i,5] >= validScale and geometry[i,4] < lower2 then
          selected := i;
          lower2 := geometry[i,4];
        end if;
      end for;
      if selected == 0 or lower2 > upper2 then
        selected := prior;
        break;
      elseif lower2 <= 0 then
        break;
      end if;
      search := C.epaSearchDirection(geometry[selected,1:3],lower2);
      vertex := pairSupport(search[2:4],posA,posB,rotA,rotB,a,b,graphA,graphB,cache,kindA);
      cache := {integer(vertex[1]),integer(vertex[2])};
      nvert := nvert+1;
      vertices[nvert,:] := vertex;
      points[nvert,:] := vertex[3:5]-vertex[6:8];
      upperK := C.projection(search[2:4],points[nvert,:]);
      if upperK < upper then
        upper := upperK;
        upper2 := upper*upper;
      end if;
      duplicate := false;
      for i in 1:vertexLimit loop
        if i == nvert then
          break;
        end if;
        if vertices[i,1] == vertex[1] and vertices[i,2] == vertex[2] then
          duplicate := true;
          break;
        end if;
      end for;
      if upper-search[1] < 1e-15 or duplicate then
        break;
      end if;
      nedge := 0;
      for i in 0:faceLimit loop
        if i > nface then
          break;
        end if;
        source := if i == 0 then selected else i;
        if i == 0 or (geometry[source,5] >= stateScale and
            C.epaFaceVisible(geometry[source,1:3],points[nvert,:],geometry[source,4]) <> 0) then
          nvalid := nvalid-(div(integer(geometry[source,5]),stateScale)-1);
          geometry[source,5] := mod(integer(geometry[source,5]),stateScale);
          next := horizon(edges,nedge,faceVertices(integer(geometry[source,5])));
          nedge := next[25];
          if nedge < 0 then
            exhausted := true;
            break;
          end if;
          edges := next[1:24];
        end if;
      end for;
      if exhausted then
        break;
      end if;
      for edge in 1:24 loop
        if edge > nedge then
          break;
        end if;
        // _get_edge publishes the low field (larger endpoint) first.
        tri := {nvert,mod(edges[edge],edgeBase)+1,div(edges[edge],edgeBase)+1};
        face := faceGeometry(points[tri[1],:],points[tri[2],:],points[tri[3],:]);
        if nface == faceLimit or face[4] == 0 then
          exhausted := true;
          break;
        end if;
        nface := nface+1;
        mark := integer(C.epaFaceWithinBounds(face[4],{lower2,upper2}));
        geometry[nface,:] := cat(1,face,{1.0*faceWord(tri,mark)});
        nvalid := nvalid+mark;
      end for;
      if exhausted or nvalid == 0 then
        break;
      end if;
    end for;
    if not exhausted and selected > 0 then
      penetration := witness(faceVertices(integer(geometry[selected,5])),
        vertices,points,geometry[selected,1:4]);
      if size(graphA,1) == 0 and (penetration[10] <> penetration[18] or penetration[10] <> penetration[26]) then
        penetration[1:7] := prismWitness(penetration[5:7],a[4:6,:],posB,rotB,b,graphB,cache[2]);
      end if;
    end if;
  end expand;

public
  function epa
    input Real seedHull[6,8], posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Integer graphA[:,:], graphB[:,:];
    input Integer kindA = 7;
    output Real penetration[33];
  algorithm
    if integer(seedHull[6,1]) < 2 then
      penetration := zeros(33);
    else
      penetration := expand(seedHull,posA,posB,rotA,rotB,a,b,graphA,graphB,kindA);
    end if;
  end epa;

  function ccd "Discrete zero-margin GJK/EPA, left geometry is a prism, box or mesh"
    input Real posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Integer graphA[:,:], graphB[:,:];
    input Real tolerance;
    input Integer kindA "1 prism vertices in a, 6 box half-size in first row, 7 mesh";
    output Real result[33] "Distance, witnesses, unused, result count and three feature pairs";
  protected
    Real seed[5,8], hull[6,8];
  algorithm
    assert((kindA == 1) == (size(graphA,1) == 0),
      "Only an unmeshed prism may use an empty support graph");
    seed := gjk(posA,posB,rotA,rotB,a,b,graphA,graphB,tolerance,kindA);
    result := zeros(33);
    result[1:7] := seed[5,2:8];
    result[9] := 1;
    if seed[5,1] >= 2 then
      hull := polytope(seed,posA,posB,rotA,rotB,a,b,graphA,graphB,kindA);
      if hull[6,1] >= 2 then
        result := expand(hull,posA,posB,rotA,rotB,a,b,graphA,graphB,kindA);
        if result[9] == 0 then
          result[1] := 1e30;
        end if;
      end if;
    end if;
  end ccd;
end PollenConvex;
