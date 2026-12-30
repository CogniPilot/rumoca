// SPDX-License-Identifier: Apache-2.0
// Multicontact feature selection, polygon clipping, and contact publication
// adapted from MuJoCo Warp 4.1.0, collision_gjk.py and collision_convex.py,
// with the two-triangle area order of MuJoCo Warp 3.8.1 and optional edge
// matching and clipping from MuJoCo Warp 4.2.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089ConvexManifold "Up to four ordered contacts per implicit convex pair"
  import C = Agibot089ConvexSupport;
  import G = Agibot089ConvexGjk;
  import E = Agibot089ConvexEpa;
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  constant Integer maxVertices = 143;
  constant Integer supportSlots = 18;
  constant Integer polygons = 278;
  constant Integer degree = 12 "Maximum number of polygon normals at a mesh vertex";
  constant Integer corners = 19 "Maximum number of vertices on a single mesh face";
  constant Integer clipLimit = 2*corners+2;

  function feature
    input Real penetration[33];
    input Integer side;
    output Integer ids[4] "Dimension, then the three zero-based vertex IDs in feature order";
  protected
    Integer a,b,c,n;
  algorithm
    a := integer(penetration[9+side]);
    b := integer(penetration[17+side]);
    c := integer(penetration[25+side]);
    n := integer(C.manifoldFeatureOrder(a,b,c));
    ids := {abs(n),a,if n < 0 then c else b,c};
  end feature;

  function intersect
    input Integer first[:], second[size(first,1)];
    output Integer common[size(first,1)] "Count and first two matches in traversal order";
  algorithm
    common := fill(0,size(first,1));
    for i in 1:size(first,1)-1 loop
      if i > first[1] or common[1] == 2 then
        break;
      end if;
      for j in 1:size(first,1)-1 loop
        if j > second[1] or common[1] == 2 then
          break;
        end if;
        if first[1+i] == second[1+j] then
          common[1] := common[1]+1;
          common[1+common[1]] := first[1+i];
        end if;
      end for;
    end for;
  end intersect;

  function featureWord "Count (slot 1) or a zero-based ID in source order"
    input Integer table[:,:], id, slot;
    output Integer value;
  protected
    Integer first, next, cursor, width;
  algorithm
    // Dense tables have shape [rows,width]. CSR tables use [width,blocks]
    // with blocks > width. Both layouts decode to width words per row.
    if size(table,1) >= size(table,2) then
      value := table[id+1,slot];
    else
      // The one-based offsets and zero-based IDs occupy one contiguous array.
      width := size(table,2);
      first := table[1+div(id,width),1+mod(id,width)];
      next := table[1+div(id+1,width),1+mod(id+1,width)];
      assert(first >= 1 and next >= first and next-first < size(table,1) and
        next-1 <= size(table,1)*width and slot <= next-first+1, "Invalid compressed feature row");
      if slot == 1 then
        value := next-first;
      else
        cursor := first+slot-3;
        value := table[1+div(cursor,width),1+mod(cursor,width)];
      end if;
    end if;
  end featureWord;

  function featureRow
    input Integer table[:,:], id;
    output Integer values[min(size(table,1),size(table,2))];
  algorithm
    if size(table,1) >= size(table,2) then
      values := table[id+1,1:min(size(table,1),size(table,2))];
    else
      values := fill(0,size(values,1));
      values[1] := featureWord(table,id,1);
      for i in 1:size(values,1)-1 loop
        if i > values[1] then
          break;
        end if;
        values[i+1] := featureWord(table,id,i+1);
      end for;
    end if;
  end featureRow;

  function normals
    input Integer kind, ids[4];
    input Real rotation[3,3], direction[3], normal[:,3];
    input Integer incidence[:,:];
    output Real result[min(size(incidence,1),size(incidence,2)),4] "Normal and polygon index per row, count in last row";
  protected
    Integer selected[size(result,1)], k, n, dim;
    Real signs[3], local[3], fallback[4];
  algorithm
    result := zeros(size(result,1),4);
    dim := ids[1];
    n := 0;
    if kind == 7 then
      selected := featureRow(incidence,ids[2]);
      if dim >= 2 then
        selected := intersect(selected,featureRow(incidence,ids[3]));
      end if;
      if dim == 3 and selected[1] > 0 then
        selected := intersect(selected,featureRow(incidence,ids[4]));
        selected[1] := min(selected[1],1);
      end if;
      n := selected[1];
      for i in 1:size(result,1)-1 loop
        if i > n then
          break;
        end if;
        k := selected[1+i];
        result[i,1:3] := C.manifoldRotateNormal(rotation,normal[k+1,:],0);
        result[i,4] := k;
      end for;
    elseif kind == 6 then
      signs := C.manifoldBoxSharedSigns(ids[2:4],dim);
      for i in 1:3 loop
        if signs[i] <> 0 then
          n := n+1;
          local := zeros(3);
          local[i] := signs[i];
          result[n,1:3] := C.manifoldRotateNormal(rotation,local,0);
          result[n,4] := 2*(i-1)+(if signs[i] < 0 then 1 else 0);
        end if;
      end for;
      if (dim == 3 and n <> 1) or (dim == 2 and (n < 1 or n > 2)) then
        fallback := C.manifoldBoxNormalFallback(rotation,direction);
        n := if fallback[4] < 0 then 0 else 1;
        result[1,:] := fallback;
      end if;
    end if;
    result[size(result,1),1] := n;
  end normals;

  function alignedFaces
    input Real left[degree+1,4], right[degree+1,4], direction[3], limits[2];
    output Integer match[2];
  protected
    Real best,score;
  algorithm
    match := {0,0};
    best := limits[2];
    for i in 1:degree loop
      if i > left[degree+1,1] then
        break;
      end if;
      if C.projection(left[i,1:3],direction) < -limits[1] then
        for j in 1:degree loop
          if j > right[degree+1,1] then
            break;
          end if;
          if C.projection(right[j,1:3],direction) > limits[1] then
            score := C.projection(left[i,1:3],right[j,1:3]);
            if score < best then
              best := score;
              match := {i,j};
            end if;
          end if;
        end for;
      end if;
    end for;
  end alignedFaces;

  function previousVertex
    input Integer polygon[:,:], face, id;
    output Integer vertex;
  protected
    Integer count;
  algorithm
    count := featureWord(polygon,face,1);
    vertex := id;
    for i in 1:min(size(polygon,1),size(polygon,2))-1 loop
      if i > count then
        break;
      elseif featureWord(polygon,face,i+1) == id then
        vertex := featureWord(polygon,face,if i == 1 then count+1 else i);
        break;
      end if;
    end for;
  end previousVertex;

  function boxCorner
    input Real rotation[3,3], extent[3], position[3];
    input Integer id, slot "Anchor, other feature corner, then X, Y and Z neighbors";
    input Boolean boxPair;
    output Real point[3];
  protected
    constant Integer roundX[5] = {0,0,0,7,0};
    constant Integer splitXY[5] = {7,0,0,0,7};
    constant Integer splitZ[5] = {7,0,7,7,0};
    Real vertex[3];
  algorithm
    vertex := C.manifoldBoxVertex(id,extent);
    if boxPair then
      point := C.manifoldRotateBoxEdge(rotation,vertex,roundX[slot],splitXY[slot],splitZ[slot]) + position;
    else
      point := C.manifoldFaceVertex(rotation,vertex,position,false);
    end if;
  end boxCorner;

  function edges
    input Integer kind, ids[4];
    input Real rotation[3,3], position[3], extent[3], witness[3], vertices[:,3];
    input Integer incidence[:,:], polygon[:,:];
    input Boolean boxPair;
    output Real candidates[min(size(incidence,1),size(incidence,2)),6] "Direction and endpoint. Last row holds anchor and count";
  protected
    constant Integer bit[3] = {1,2,4};
    Real endpoints[2,3], anchor[3], endpoint[3];
    Integer n, id, index;
  algorithm
    candidates := zeros(size(candidates,1),6);
    if kind == 3 then
      endpoints := C.manifoldCapsuleEdge(rotation[:,3],position,witness,extent[2]);
      candidates[1,1:3] := rotation[:,3];
      candidates[1,4:6] := endpoints[2,:];
      candidates[size(candidates,1),1:3] := endpoints[1,:];
      candidates[size(candidates,1),4] := 1;
      return;
    end if;
    id := ids[2];
    if kind == 6 then
      anchor := boxCorner(rotation,extent,position,id,1,boxPair);
      n := 3;
    else
      anchor := C.manifoldFaceVertex(rotation,vertices[id+1,:],position,false);
      n := featureWord(incidence,id,1);
    end if;
    if ids[1] == 2 then
      n := 1;
    end if;
    for i in 1:size(candidates,1)-1 loop
      if i > n then
        break;
      end if;
      index := ids[3];
      if kind == 6 then
        if ids[1] == 1 then
          index := id + (if mod(div(id,bit[i]),2) == 0 then bit[i] else -bit[i]);
        end if;
        endpoint := boxCorner(rotation,extent,position,index,if ids[1] == 1 then i+2 else 2,boxPair);
      else
        if ids[1] == 1 then
          index := previousVertex(polygon,featureWord(incidence,id,i+1),id);
        end if;
        endpoint := C.manifoldFaceVertex(rotation,vertices[index+1,:],position,false);
      end if;
      candidates[i,1:3] := C.manifoldUnitDirection(endpoint-anchor,false);
      candidates[i,4:6] := endpoint;
    end for;
    candidates[size(candidates,1),1:3] := anchor;
    candidates[size(candidates,1),4] := n;
  end edges;

  function alignedEdge
    input Real candidates[degree+1,6], faces[degree+1,4], direction[3], tolerance;
    input Boolean warp42;
    output Integer match[2];
  protected
    Real directions[2,3], best, score;
  algorithm
    match := {0,0};
    directions := zeros(2,3);
    // Warp 4.2 keeps the face most aligned with the contact direction.
    best := tolerance;
    for i in 1:degree loop
      if i > faces[degree+1,1] or (not warp42 and match[1] > 0) then
        break;
      end if;
      score := C.projection(faces[i,1:3],direction);
      if score > best then
        for j in 1:degree loop
          if j > candidates[degree+1,4] then
            break;
          end if;
          directions[1,:] := candidates[j,1:3];
          directions[2,:] := faces[i,1:3];
          if C.manifoldEdgeAligned(directions) <> 0 then
            best := score;
            match := {j,i};
            break;
          end if;
        end for;
      end if;
    end for;
  end alignedEdge;

  function recoverFace
    input Integer kind, faceId;
    input Real rotation[3,3], position[3], extent[3], vertices[:,3];
    input Integer polygon[:,:];
    input Boolean boxPair;
    output Real result[min(size(polygon,1),size(polygon,2)),3];
  protected
    Integer count, vertex;
  algorithm
    result := zeros(size(result,1),3);
    if kind == 6 then
      result[1:4,:] := C.manifoldBoxFace(rotation,position,extent,faceId,boxPair);
      result[size(result,1),1] := 4;
    else
      count := featureWord(polygon,faceId,1);
      for i in 1:size(result,1)-1 loop
        if i > count then
          break;
        end if;
        vertex := featureWord(polygon,faceId,2+count-i);
        result[i,:] := C.manifoldFaceVertex(rotation,vertices[vertex+1,:],position,false);
      end for;
      result[size(result,1),1] := count;
    end if;
  end recoverFace;

  function reduceQuad
    input Real polygon[:,3];
    input Integer n;
    input Boolean twoTriangles = false;
    output Integer result[4];
  protected
    Integer b,c,d,j;
    Real best,area;
  algorithm
    b := 2;
    c := 3;
    d := 4;
    result := {1,b,c,d};
    best := C.clipQuadArea(polygon[1,:],polygon[b,:],polygon[c,:],polygon[d,:],twoTriangles);
    for a in 1:size(polygon,1) loop
      if a > n then
        break;
      end if;
      for nextD in 1:size(polygon,1) loop
        j := if d == n then 1 else d+1;
        area := C.clipQuadArea(polygon[a,:],polygon[b,:],polygon[c,:],polygon[j,:],twoTriangles);
        if area <= best then
          break;
        end if;
        d := j;
        best := area;
        result := {a,b,c,d};
        for middle in 1:size(polygon,1) loop
          j := if c == n then 1 else c+1;
          area := C.clipQuadArea(polygon[a,:],polygon[b,:],polygon[j,:],polygon[d,:],twoTriangles);
          if area <= best then
            break;
          end if;
          c := j;
          best := area;
          result := {a,b,c,d};
        end for;
        for nextB in 1:size(polygon,1) loop
          j := if b == n then 1 else b+1;
          area := C.clipQuadArea(polygon[a,:],polygon[j,:],polygon[c,:],polygon[d,:],twoTriangles);
          if area <= best then
            break;
          end if;
          b := j;
          best := area;
          result := {a,b,c,d};
        end for;
      end for;
      if b == a then
        b := if b == n then 1 else b+1;
        if c == b then
          c := if c == n then 1 else c+1;
          if d == c then
            d := if d == n then 1 else d+1;
          end if;
        end if;
      end if;
    end for;
  end reduceQuad;

  function reduceSegment
    input Real polygon[clipLimit,3];
    input Integer n;
    output Integer endpoints[4];
  protected
    Real largest, squared, delta[3];
  algorithm
    largest := 0;
    endpoints := {1,2,0,0};
    for i in 1:clipLimit loop
      if i >= n then
        break;
      end if;
      for j in 1:clipLimit loop
        if j > n then
          break;
        end if;
        if j > i then
          delta := polygon[j,:]-polygon[i,:];
          squared := C.projection(delta,delta);
          if squared > largest then
            largest := squared;
            endpoints := {i,j,0,0};
          end if;
        end if;
      end for;
    end for;
  end reduceSegment;

  function clipSegment "MuJoCo Warp 4.2 _edge_clip, for bounded convex faces"
    input Real reference[corners+1,3], incident[corners+1,3], plane[3], direction[3], margin;
    output Real witnesses[5,7];
  protected
    Real first[3], second[3], span[3], boundary[4], point[3], separation[3];
    Real firstDistance, secondDistance, denominator, fraction, scale2;
    Integer nref, j, count;
    Boolean insideFirst, insideSecond, emit;
  algorithm
    witnesses := zeros(5,7);
    nref := integer(reference[corners+1,1]);
    first := incident[1,:];
    second := incident[2,:];
    span := second-first;
    for edge in 1:corners loop
      if edge > nref then
        break;
      end if;
      j := if edge == nref then 1 else edge+1;
      boundary := C.clipPlane(reference[edge,:],reference[j,:],plane);
      firstDistance := C.projection(first-reference[edge,:],boundary[1:3]);
      secondDistance := C.projection(second-reference[edge,:],boundary[1:3]);
      insideFirst := firstDistance > -1e-10;
      insideSecond := secondDistance > -1e-10;
      if not insideFirst and not insideSecond then
        return;
      end if;
      denominator := firstDistance-secondDistance;
      if insideFirst <> insideSecond and denominator <> 0 then
        fraction := min(1,max(firstDistance/denominator,0));
        for axis in 1:3 loop
          point[axis] := fusedMultiplyAdd(fraction,second[axis]-first[axis],first[axis]);
        end for;
        if insideFirst then
          second := point;
        else
          first := point;
        end if;
      end if;
    end for;
    count := 0;
    if C.clipWithinMargin(first,reference[1,:],plane,margin) <> 0 then
      witnesses[1,:] := C.clipWitness(first,reference[1,:],plane,direction);
      count := 1;
    end if;
    if C.clipWithinMargin(second,reference[1,:],plane,margin) <> 0 then
      emit := true;
      if count == 1 then
        scale2 := max(C.projection(span,span),max(C.projection(first,first),C.projection(second,second)));
        separation := second-first;
        emit := C.projection(separation,separation) > 1e-12*scale2;
      end if;
      if emit then
        count := count+1;
        witnesses[count,:] := C.clipWitness(second,reference[1,:],plane,direction);
      end if;
    end if;
    witnesses[5,1] := count;
  end clipSegment;

  function clip
    input Real reference[corners+1,3], incident[corners+1,3], plane[3], direction[3], margin;
    input Boolean warp42;
    output Real witnesses[5,7] "Four pairs of contact points and distances, count in last row";
  protected
    Real polygon[clipLimit,3], next[clipLimit,3], boundary[4], state[5];
    Integer nref, nincident, n, count, j, selected[4];
  algorithm
    witnesses := zeros(5,7);
    nref := integer(reference[corners+1,1]);
    nincident := integer(incident[corners+1,1]);
    if nref < 3 then
      return;
    end if;
    if warp42 and nincident == 2 then
      witnesses := clipSegment(reference,incident,plane,direction,margin);
      return;
    end if;
    n := nincident;
    polygon := zeros(clipLimit,3);
    next := zeros(clipLimit,3);
    polygon[1:corners,:] := incident[1:corners,:];
    for edge in 1:corners loop
      if edge > nref then
        break;
      end if;
      j := if edge == nref then 1 else edge+1;
      boundary := C.clipPlane(reference[edge,:],reference[j,:],plane);
      count := 0;
      for i in 1:clipLimit loop
        if i > n then
          break;
        end if;
        j := if i == n then 1 else i+1;
        state := C.clipEdge(reference[edge,:],boundary[1:3],polygon[i,:],polygon[j,:],boundary[4]);
        if state[4] <> 0 then
          count := count+1;
          next[count,:] := state[1:3];
        end if;
        if state[5] <> 0 then
          count := count+1;
          next[count,:] := polygon[j,:];
        end if;
      end for;
      polygon := next;
      n := count;
    end for;
    count := 0;
    for i in 1:clipLimit loop
      if i > n then
        break;
      end if;
      if C.clipWithinMargin(polygon[i,:],reference[1,:],plane,margin) <> 0 then
        count := count+1;
        polygon[count,:] := polygon[i,:];
      end if;
    end for;
    selected := {1,2,3,4};
    if nincident == 2 and count > 2 then
      selected := reduceSegment(polygon,count);
      count := 2;
    elseif count > 4 then
      selected := reduceQuad(polygon,count);
      count := 4;
    end if;
    for i in 1:4 loop
      if i > count then
        break;
      end if;
      witnesses[i,:] := C.clipWitness(polygon[selected[i],:],reference[1,:],plane,direction);
    end for;
    witnesses[5,1] := count;
  end clip;

  function manifold
    input Integer kinds[2];
    input Real penetration[33], margin, origin[3], firstRotation[3,3], secondRotation[3,3];
    input Real firstSize[3], secondSize[3];
    input Real firstVertices[maxVertices,3], secondVertices[maxVertices,3];
    input Real firstNormals[polygons,3], secondNormals[polygons,3];
    input Integer firstMap[maxVertices,degree+1], secondMap[maxVertices,degree+1];
    input Integer firstPolygons[polygons,corners+1], secondPolygons[polygons,corners+1];
    input Boolean warp42;
    output Real result[5,7];
  protected
    Integer leftIds[4], rightIds[4], match[2], side, i, j;
    Real left[degree+1,4], right[degree+1,4], direction[3], limits[2], plan[4], tolerance;
    Real candidates[degree+1,6], firstFace[corners+1,3], secondFace[corners+1,3];
    Real plane[3], incidentDirection[3], normal[3], margins[3], clipped[5,7], x1[3], x2[3];
    Boolean tryFirst, boxPair;
  algorithm
    boxPair := kinds[1] == 6 and kinds[2] == 6;
    result := zeros(5,7);
    result[1,1:6] := penetration[2:7];
    result[1,7] := penetration[1];
    result[5,1] := 1;
    if penetration[8] < 0 then
      return;
    end if;
    leftIds := feature(penetration,1);
    rightIds := feature(penetration,2);
    direction := penetration[5:7]-penetration[2:4];
    left := normals(kinds[1],leftIds,firstRotation,-direction,firstNormals,firstMap);
    right := normals(kinds[2],rightIds,secondRotation,direction,secondNormals,secondMap);
    limits := C.manifoldTolerances(direction);
    match := alignedFaces(left,right,direction,limits);
    side := 0;
    candidates := zeros(degree+1,6);
    if match[1] == 0 then
      plan := C.manifoldEdgeTrials({leftIds[1],rightIds[1],integer(left[degree+1,1]),integer(right[degree+1,1])},boxPair);
      for trial in 1:2 loop
        if trial > plan[1] then
          break;
        end if;
        tryFirst := (trial == 1) <> (plan[2] <> 0);
        tolerance := if warp42 then max(-limits[2]*sqrt(C.projection(direction,direction)),1e-15)
          else if trial == 1 then 1e-15 else limits[1];
        if tryFirst and plan[3] <> 0 then
          candidates := edges(kinds[1],leftIds,firstRotation,zeros(3),firstSize,penetration[2:4],
            firstVertices,firstMap,firstPolygons,boxPair);
          match := alignedEdge(candidates,right,direction,tolerance,warp42);
        elseif not tryFirst and plan[4] <> 0 then
          candidates := edges(kinds[2],rightIds,secondRotation,origin,secondSize,penetration[5:7],
            secondVertices,secondMap,secondPolygons,boxPair);
          match := alignedEdge(candidates,left,-direction,tolerance,warp42);
        end if;
        if match[1] <> 0 then
          side := if tryFirst then 1 else 2;
          break;
        end if;
      end for;
    end if;
    if match[1] == 0 then
      return;
    end if;
    i := if side == 2 then match[2] else match[1];
    j := match[2];
    if side == 1 then
      firstFace := zeros(corners+1,3);
      firstFace[1,:] := candidates[degree+1,1:3];
      firstFace[2,:] := candidates[match[1],4:6];
      firstFace[corners+1,1] := 2;
    else
      firstFace := recoverFace(kinds[1],integer(left[i,4]),firstRotation,zeros(3),firstSize,firstVertices,firstPolygons,boxPair);
    end if;
    if side == 2 then
      secondFace := zeros(corners+1,3);
      secondFace[1,:] := candidates[degree+1,1:3];
      secondFace[2,:] := candidates[match[1],4:6];
      secondFace[corners+1,1] := 2;
    else
      secondFace := recoverFace(kinds[2],integer(right[j,4]),secondRotation,origin,secondSize,secondVertices,secondPolygons,boxPair);
    end if;
    margins := C.manifoldUninflatedMargins({margin,margin},{kinds[1] == 3,kinds[2] == 3});
    if side == 1 then
      plane := right[j,1:3];
      incidentDirection := -plane;
      normal := incidentDirection;
      clipped := clip(secondFace,firstFace,plane,incidentDirection,margins[3],warp42);
    else
      plane := left[i,1:3];
      incidentDirection := if side == 2 then -plane else right[j,1:3];
      normal := -incidentDirection;
      clipped := clip(firstFace,secondFace,plane,incidentDirection,margins[3],warp42);
    end if;
    if clipped[5,1] > 0 then
      result[5,1] := clipped[5,1];
      for k in 1:4 loop
        if k > clipped[5,1] then
          break;
        end if;
        x1 := if side == 1 then clipped[k,4:6] else clipped[k,1:3];
        x2 := if side == 1 then clipped[k,1:3] else clipped[k,4:6];
        result[k,:] := C.manifoldAdjustMargins(x1,x2,normal,clipped[k,7],margins[1],margins[2],margins[3]);
      end for;
    end if;
  end manifold;

  function contacts
    input Integer kinds[2];
    input Real firstMarginGap[2], secondMarginGap[2], firstPosition[3], secondPosition[3];
    input Real firstOrientation[4], secondOrientation[4], firstSize[3], secondSize[3];
    input Real firstVertices[maxVertices,3], secondVertices[maxVertices,3];
    input Real firstNormals[polygons,3], secondNormals[polygons,3];
    input Integer firstMap[maxVertices,degree+1], secondMap[maxVertices,degree+1];
    input Integer firstPolygons[polygons,corners+1], secondPolygons[polygons,corners+1];
    input Real penetration[33];
    input Boolean warp42;
    output Real records[26] "Count, four distance/midpoint records by collision ID, and shared contact frame";
  protected
    Real marginGap[2], placement[4], adjusted[2], witnesses[5,7], frame[3,3], rawNormal[3];
    Real contact[4], publication[4];
  algorithm
    records := zeros(26);
    marginGap := C.ccdPairMarginGap(firstMarginGap,secondMarginGap);
    adjusted := C.ccdPairDistance(penetration[1],marginGap[1],marginGap[2],-1);
    if adjusted[2] == 0 or penetration[9] == 0 then
      return;
    end if;
    placement := C.ccdPairOrigin(firstPosition,secondPosition,marginGap[2],-1);
    witnesses := manifold(kinds,penetration,marginGap[1],placement[1:3],C.ccdGeometryRotation(firstOrientation,false),
      C.ccdGeometryRotation(secondOrientation,true),firstSize,secondSize,firstVertices,secondVertices,firstNormals,
      secondNormals,firstMap,secondMap,firstPolygons,secondPolygons,warp42);
    rawNormal := witnesses[1,1:3]-witnesses[1,4:6];
    frame := C.ccdContactFrame(if adjusted[1] <= marginGap[1] then rawNormal else -rawNormal);
    for i in 1:4 loop
      if i > witnesses[5,1] then
        break;
      end if;
      contact := C.ccdContactPosition(witnesses[i,1:3],witnesses[i,4:6],firstPosition,witnesses[i,7],marginGap[1]);
      publication := C.ccdPublication(contact[1],marginGap[1],marginGap[2],0,3,{-1,-1});
      if publication[1] <> 0 then
        records[1] := records[1]+1;
        for j in 1:4 loop
          records[1+4*(i-1)+j] := contact[j];
        end for;
      end if;
    end for;
    if records[1] > 0 then
      records[18:20] := frame[1,:];
      records[21:23] := frame[2,:];
      records[24:26] := frame[3,:];
    end if;
  end contacts;

  input Real firstNormals[polygons,3] = zeros(polygons,3), secondNormals[polygons,3] = zeros(polygons,3);
  input Integer firstMap[maxVertices,degree+1] = fill(0,maxVertices,degree+1);
  input Integer secondMap[maxVertices,degree+1] = fill(0,maxVertices,degree+1);
  input Integer firstPolygons[polygons,corners+1] = fill(0,polygons,corners+1);
  input Integer secondPolygons[polygons,corners+1] = fill(0,polygons,corners+1);
  input Real firstVertices[maxVertices,3] = zeros(maxVertices,3), secondVertices[maxVertices,3] = zeros(maxVertices,3);
  input Real firstGraph[maxVertices,supportSlots,4] = zeros(maxVertices,supportSlots,4), secondGraph[maxVertices,supportSlots,4] = zeros(maxVertices,supportSlots,4);
  input Integer kinds[2] = {3,7};
  input Boolean warp42 = false "Use MuJoCo Warp 4.2 matching and clipping for incident edges";
  input Real tolerance = 1e-6, firstMarginGap[2] = zeros(2), secondMarginGap[2] = zeros(2);
  input Real firstPosition[3] = zeros(3), secondPosition[3] = ones(3);
  input Real firstOrientation[4] = {1,0,0,0}, secondOrientation[4] = {1,0,0,0};
  input Real firstSize[3] = ones(3), secondSize[3] = ones(3);
  output Real phase[65] = G.gjkPhase(kinds, tolerance, firstMarginGap, secondMarginGap, firstPosition, secondPosition,
    firstOrientation, secondOrientation, firstSize, secondSize, firstVertices, secondVertices, firstGraph, secondGraph);
  output Real penetration[33] = E.epaPhase(kinds, tolerance, firstMarginGap, secondMarginGap,
    firstPosition, secondPosition, firstOrientation, secondOrientation, firstSize, secondSize,
    firstVertices, secondVertices, firstGraph, secondGraph, phase);
  output Real records[26] = contacts(kinds,firstMarginGap,secondMarginGap,firstPosition,secondPosition,
    firstOrientation,secondOrientation,firstSize,secondSize,firstVertices,secondVertices,firstNormals,secondNormals,
    firstMap,secondMap,firstPolygons,secondPolygons,penetration,warp42);
end Agibot089ConvexManifold;
