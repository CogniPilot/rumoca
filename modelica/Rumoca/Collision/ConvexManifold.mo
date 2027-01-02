// SPDX-License-Identifier: Apache-2.0
// Convex mesh feature recovery adapted to Modelica from MuJoCo 4.1.0, engine_collision_gjk.c.
// Copyright 2024 DeepMind Technologies Limited
within Rumoca.Collision;
package ConvexManifold "Clip incident contact features against a finite reference polygon"
  constant Real faceTolerance = 0.996 "Least cosine between the normals of an opposed face pair (MuJoCo mjFACE_TOL)";
  constant Real edgeTolerance = 0.0888 "Largest cosine between an edge and a face it lies along (MuJoCo mjEDGE_TOL)";
  function clip "Return up to four witness pairs from an incident polygon or edge"
    input Real reference[:, 3] "Ordered vertices of the reference polygon";
    input Integer referenceCount "Active vertices in the reference polygon";
    input Real incident[:, 3] "Ordered incident vertices, or two endpoints of an edge";
    input Integer incidentCount "Active vertices in the incident feature";
    input Real referenceNormal[3] "Unit outward normal of the reference polygon";
    input Real witnessNormal[3] = referenceNormal "Unit direction from the incident witness to the reference witness";
    input Real margin = 0
      "Largest kept height of a clipped vertex above the reference plane. MuJoCo 4.1.0 also inflates
      both shapes by their geom margins before it clips; clip has no such step, so it matches MuJoCo
      only for geoms with zero margin, as every bench geom has";
    input Real tolerance = 1e-12 "Distance tolerance for points on a clipping plane";
    output Real referencePoints[4, 3];
    output Real incidentPoints[4, 3];
    output Real gaps[4] "Signed gap of each witness pair; negative for penetration";
    output Integer count;
  protected
    Real unusedArea;
  algorithm
    (referencePoints,incidentPoints,gaps,count,unusedArea):=clipWithArea(
      reference,referenceCount,incident,incidentCount,referenceNormal,witnessNormal,margin,tolerance,false);
  end clip;

  function clipWithArea "Clip the same contact features, optionally measuring projected coverage"
    input Real reference[:,3];
    input Integer referenceCount;
    input Real incident[:,3];
    input Integer incidentCount;
    input Real referenceNormal[3],witnessNormal[3],margin;
    input Real tolerance=1e-12;
    input Boolean measure=true;
    output Real referencePoints[4,3],incidentPoints[4,3],gaps[4];
    output Integer count;
    output Real area "Projected area within the side planes before depth filtering and point reduction";
  protected
    Real polygon[size(reference, 1) + size(incident, 1), 3];
    Real kept[size(reference, 1) + size(incident, 1), 3];
    Real centroid[3];
    Real inward[3];
    Real inwardLength;
    Real vertex[3];
    Integer active;
    Integer next;
    Integer indices[4];
  algorithm
    assert(referenceCount >= 3 and referenceCount <= size(reference, 1) and
      incidentCount >= 2 and incidentCount <= size(incident, 1),
      "A convex manifold requires a reference polygon and an incident polygon or edge");
    assert(margin >= 0 and tolerance >= 0 and referenceNormal * referenceNormal > 0 and
      witnessNormal * witnessNormal > 0,
      "A convex manifold requires valid normals and a nonnegative margin and tolerance");
    centroid := zeros(3);
    for i in 1:size(reference, 1) loop
      if i > referenceCount then
        break;
      end if;
      centroid := centroid + reference[i,:] / referenceCount;
    end for;
    polygon := cat(1, incident, zeros(size(reference, 1), 3));
    active := incidentCount;
    for i in 1:size(reference, 1) loop
      if i > referenceCount or active == 0 then
        break;
      end if;
      next := if i < referenceCount then i + 1 else 1;
      inward := cross(reference[next,:] - reference[i,:], referenceNormal);
      inwardLength := sqrt(inward * inward);
      if inwardLength > 0 then
        inward := inward / inwardLength;
        if inward * (centroid - reference[i,:]) < 0 then
          inward := -inward;
        end if;
        (polygon, active) := clipHalfSpace(polygon, active, reference[i,:], inward, tolerance);
      end if;
    end for;
    area:=0;
    if measure then
      for i in 3:size(polygon,1) loop
        if i > active then
          break;
        end if;
        area:=area+0.5*abs(referenceNormal*cross(polygon[i-1,:]-polygon[1,:],polygon[i,:]-polygon[1,:]));
      end for;
    end if;
    // Drop clipped vertices that lie farther than the margin above the reference plane.
    kept := zeros(size(kept, 1), 3);
    next := 0;
    for i in 1:size(polygon, 1) loop
      if i > active then
        break;
      end if;
      if (polygon[i,:] - reference[1,:]) * referenceNormal <= margin then
        next := next + 1;
        kept[next,:] := polygon[i,:];
      end if;
    end for;
    (indices, count) := chooseContacts(kept, next, incidentCount == 2);
    referencePoints := zeros(4, 3);
    incidentPoints := zeros(4, 3);
    gaps := zeros(4);
    for i in 1:4 loop
      if i > count then
        break;
      end if;
      // Project each vertex onto the reference plane, then measure its own gap along the witness normal.
      vertex := kept[indices[i],:];
      referencePoints[i,:] := vertex - ((vertex - reference[1,:]) * referenceNormal) * referenceNormal;
      gaps[i] := (vertex - referencePoints[i,:]) * witnessNormal;
      incidentPoints[i,:] := referencePoints[i,:] + gaps[i] * witnessNormal;
    end for;
    annotation(Documentation(info="<html>
<p>Clips the incident feature against the side planes of the reference polygon.
Both vertex orderings are accepted for the reference polygon. The incident
vertices retain their cyclic order. Vertices more than the margin above the
reference plane are dropped. Each surviving vertex is projected onto the
reference plane, and its gap is measured along the witness normal, which
defaults to the reference face normal, so every pair has its own gap. See
<a href='https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_collision_gjk.c'>MuJoCo's convex multicontact recovery</a>.</p>
<p>The polygon clip follows
<a href='https://doi.org/10.1145/360767.360802'>Sutherland and Hodgman (1974)</a>.</p>
</html>"));
  end clipWithArea;

  function boxHull "Recover a finite box–mesh manifold from the box and hull topology"
    input Real boxOrigin[3];
    input Real boxRotation[3, 3];
    input Real boxHalfExtent[3];
    input Real meshOrigin[3];
    input Real meshVertices[:, 3] "Hull vertices in the query frame";
    input Integer meshFaceVertices[:, :] "One-based polygon indices in cyclic order";
    input Integer meshFaceSize[size(meshFaceVertices, 1)];
    input Real meshFaceNormals[size(meshFaceVertices, 1), 3] "Unit outward normals in the query frame";
    input Real tolerance = 1e-10;
    input Integer maxIterations = 96;
    output Real points[4, 3] "Midpoints of the paired witnesses";
    output Real normal[3] "Normal from the box toward the mesh";
    output Real gap "Signed distance of the convex query; negative for penetration";
    output Integer count;
    output Boolean converged;
    output Real gaps[4] "Signed gap of each contact";
  protected
    Real boxVertices[8, 3];
    Real pointA[3];
    Real pointB[3];
    Real closestNormal[3];
    Real featureA[3, 3];
    Real featureB[3, 3];
  algorithm
    points := zeros(4, 3);
    normal := zeros(3);
    gap := 0;
    gaps := zeros(4);
    count := 0;
    converged := true;
    assert(min(boxHalfExtent) > 0 and size(meshVertices, 1) > 0 and size(meshFaceVertices, 1) > 0,
      "Box and hull must have finite dimensions and at least one face");
    boxVertices := ConvexPolytope.boxVertices(boxOrigin, boxRotation, boxHalfExtent);
    (gap, pointA, pointB, closestNormal, converged, featureA, featureB) :=
      ConvexPolytope.signedDistanceWithFeatures(boxVertices, meshVertices, boxOrigin - meshOrigin,
        tolerance, maxIterations, requireSeparationDistance = false);
    if converged and gap < 0 then
      (points, normal, gaps, count) := boxHullFromFeatures(boxVertices, boxRotation, meshVertices,
        meshFaceVertices, meshFaceSize, meshFaceNormals, featureA, featureB,
        pointA, pointB, -closestNormal, gap);
    end if;
  end boxHull;

  function hullHull "Recover the contact manifold of two finite convex meshes"
    input Real verticesA[:,3] "Vertices of the first hull in the query frame";
    input Integer faceOffsetsA[:] "One-based offsets with a terminal end offset";
    input Integer faceVerticesA[:] "One-based vertex IDs in cyclic face order";
    input Integer maxFaceVerticesA "Capacity of the largest face";
    input Real faceNormalsA[size(faceOffsetsA,1)-1,3] "Unit outward normals in the query frame";
    input Real verticesB[:,3] "Vertices of the second hull in the query frame";
    input Integer faceOffsetsB[:] "One-based offsets with a terminal end offset";
    input Integer faceVerticesB[:] "One-based vertex IDs in cyclic face order";
    input Integer maxFaceVerticesB "Capacity of the largest face";
    input Real faceNormalsB[size(faceOffsetsB,1)-1,3];
    input Real centerDifference[3] "Center of A minus the center of B, for the initial search direction";
    input Real tolerance(min=0) = 1e-10;
    input Integer maxIterations(min=1) = 96;
    output Real points[4,3] "Midpoints of the witness pairs";
    output Real normal[3] "Contact normal from A to B";
    output Real gap "Signed distance of the convex query; negative for penetration";
    output Integer count;
    output Boolean converged;
    output Real gaps[4] "Signed gap of each contact";
  protected
    Real pointA[3];
    Real pointB[3];
    Real closestNormal[3];
    Real featureA[3,3];
    Real featureB[3,3];
  algorithm
    points := zeros(4,3);
    normal := zeros(3);
    gaps := zeros(4);
    count := 0;
    (gap,pointA,pointB,closestNormal,converged,featureA,featureB) :=
      ConvexPolytope.signedDistanceWithFeatures(verticesA,verticesB,centerDifference,
        tolerance,maxIterations,requireSeparationDistance=false);
    if converged and gap < 0 then
      (points,normal,gaps,count) := hullHullFromFeatures(verticesA,faceOffsetsA,faceVerticesA,maxFaceVerticesA,faceNormalsA,
        verticesB,faceOffsetsB,faceVerticesB,maxFaceVerticesB,faceNormalsB,featureA,featureB,
        pointA,pointB,-closestNormal,gap);
    end if;
    annotation(Documentation(info="<html>
<p>Uses GJK/EPA to recover the witness pair and the supporting simplex.
When the simplex identifies compatible finite faces or edges, it also uses
their clipped intersection, with a gap for each contact. See the <a href='https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_collision_gjk.c'>MuJoCo native convex manifold method</a>.</p>
</html>"));
  end hullHull;

  function boxHullFromFeatures "Select and clip the paired support features of a finite box and convex hull"
    input Real boxVertices[8, 3];
    input Real boxRotation[3, 3];
    input Real meshVertices[:, 3] "Hull vertices in the query frame";
    input Integer meshFaceVertices[:, :] "One-based polygon indices in cyclic order";
    input Integer meshFaceSize[size(meshFaceVertices, 1)];
    input Real meshFaceNormals[size(meshFaceVertices, 1), 3] "Unit outward normals in the query frame";
    input Real featureA[3, 3];
    input Real featureB[3, 3];
    input Real witnessA[3] "Penetration witness on the box";
    input Real witnessB[3] "Penetration witness on the mesh";
    input Real penetrationNormal[3];
    input Real gap;
    output Real points[4, 3];
    output Real normal[3];
    output Real gaps[4];
    output Integer count;
  protected
    constant Integer boxFaces[6, 4] = [1, 5, 7, 3; 6, 2, 4, 8; 6, 5, 1, 2;
      4, 3, 7, 8; 2, 1, 3, 4; 5, 6, 8, 7];
    constant Real boxLocalNormals[6, 3] = [1, 0, 0; -1, 0, 0; 0, 1, 0;
      0, -1, 0; 0, 0, 1; 0, 0, -1];
    Real direction[3] = witnessB - witnessA "From the box witness to the mesh witness";
    Real boxNormals[6, 3];
    Integer idsA[3];
    Integer idsB[3];
    Integer dimA;
    Integer dimB;
    Real facesA[6];
    Real facesB[size(meshFaceVertices, 1)];
    Integer boxFace;
    Integer meshFace;
    Integer edgeOnBox;
    Integer edgeOnMesh;
    Real boxEnds[3, 3];
    Real meshEnds[max(1, size(meshFaceVertices, 1)), 3];
    Integer boxEdgeCount;
    Integer meshEdgeCount;
    Real polygonA[4, 3];
    Real polygonB[size(meshFaceVertices, 2), 3];
    Real clippedA[4, 3];
    Real clippedB[4, 3];
    Integer clippedCount;
    Boolean meshEdgeFirst;
    Boolean tryMeshEdge;
  algorithm
    points := zeros(4, 3);
    points[1,:] := 0.5 * (witnessA + witnessB);
    normal := penetrationNormal;
    gaps := zeros(4);
    gaps[1] := gap;
    count := 1;
    idsA := distinctVertices(boxVertices, featureA);
    idsB := distinctVertices(meshVertices, featureB);
    assert(idsA[1] > 0 and idsB[1] > 0, "EPA features must resolve to vertices of both hulls");
    dimA := if idsA[3] > 0 then 3 else if idsA[2] > 0 then 2 else 1;
    dimB := if idsB[3] > 0 then 3 else if idsB[2] > 0 then 2 else 1;
    boxNormals := {boxRotation * boxLocalNormals[i,:] for i in 1:6};
    facesA := incidentFaces(boxFaces, fill(4, 6), idsA, dimA);
    // A triangle off one face, or a space diagonal, keeps only a face nearly along the normal.
    if dimA == 3 and sum(facesA) <> 1 or dimA == 2 and sum(facesA) == 0 then
      facesA := {if boxNormals[i,:] * normal > faceTolerance then 1 else 0 for i in 1:6};
    end if;
    facesB := incidentFaces(meshFaceVertices, meshFaceSize, idsB, dimB);
    (boxFace, meshFace) := opposingFaces(boxNormals, facesA, meshFaceNormals, facesB, faceTolerance, direction);
    edgeOnBox := 0;
    edgeOnMesh := 0;
    boxEnds := zeros(3, 3);
    meshEnds := zeros(size(meshEnds, 1), 3);
    boxEdgeCount := 0;
    meshEdgeCount := 0;
    if boxFace == 0 then
      meshEdgeFirst := (dimB < dimA or sum(facesB) == 0) and dimB < 3 and sum(facesA) > 0;
      for attempt in 1:2 loop
        tryMeshEdge := if attempt == 1 then meshEdgeFirst else not meshEdgeFirst;
        if not tryMeshEdge and dimA < 3 and sum(facesB) > 0 then
          (boxEnds, boxEdgeCount) := boxIncidentEdges(boxVertices, idsA, dimA);
          (meshFace, edgeOnBox) := faceAndEdge(meshFaceNormals, facesB, boxVertices[idsA[1],:],
            boxEnds, boxEdgeCount, edgeTolerance, direction);
        elseif tryMeshEdge and dimB < 3 and sum(facesA) > 0 then
          (meshEnds, meshEdgeCount) := meshIncidentEdges(meshVertices, meshFaceVertices, meshFaceSize, facesB, idsB, dimB);
          (boxFace, edgeOnMesh) := faceAndEdge(boxNormals, facesA, meshVertices[idsB[1],:],
            meshEnds, meshEdgeCount, edgeTolerance, -direction);
        end if;
        if edgeOnBox > 0 or edgeOnMesh > 0 then
          break;
        end if;
      end for;
    end if;
    polygonA := zeros(4, 3);
    polygonB := zeros(size(polygonB, 1), 3);
    if boxFace > 0 then
      polygonA := polygonVertices(boxVertices, boxFaces[boxFace,:], 4);
    end if;
    if meshFace > 0 then
      polygonB := polygonVertices(meshVertices, meshFaceVertices[meshFace,:], meshFaceSize[meshFace]);
    end if;
    clippedCount := 0;
    clippedA := zeros(4, 3);
    clippedB := zeros(4, 3);
    if edgeOnBox > 0 then
      (clippedB, clippedA, gaps, clippedCount) := clip(polygonB, meshFaceSize[meshFace],
        {boxVertices[idsA[1],:], boxEnds[edgeOnBox,:]}, 2, meshFaceNormals[meshFace,:]);
      normal := -meshFaceNormals[meshFace,:];
    elseif edgeOnMesh > 0 then
      (clippedA, clippedB, gaps, clippedCount) := clip(polygonA, 4,
        {meshVertices[idsB[1],:], meshEnds[edgeOnMesh,:]}, 2, boxNormals[boxFace,:]);
      normal := boxNormals[boxFace,:];
    elseif boxFace > 0 and meshFace > 0 then
      (clippedA, clippedB, gaps, clippedCount) := clip(polygonA, 4, polygonB, meshFaceSize[meshFace],
        boxNormals[boxFace,:], witnessNormal = -meshFaceNormals[meshFace,:]);
      normal := -meshFaceNormals[meshFace,:];
    end if;
    if clippedCount > 0 then
      points := 0.5 * (clippedA + clippedB);
      count := clippedCount;
    else
      normal := penetrationNormal;
      gaps := zeros(4);
      gaps[1] := gap;
    end if;
  end boxHullFromFeatures;

  function hullHullFromFeatures "Clip convex feature faces recovered from an existing penetration query"
    input Real verticesA[:,3];
    input Integer faceOffsetsA[:] "One-based offsets with a terminal end offset";
    input Integer faceVerticesA[:] "One-based vertex IDs in cyclic face order";
    input Integer maxFaceVerticesA "Capacity of the largest face";
    input Real faceNormalsA[size(faceOffsetsA,1)-1,3];
    input Real verticesB[:,3];
    input Integer faceOffsetsB[:] "One-based offsets with a terminal end offset";
    input Integer faceVerticesB[:] "One-based vertex IDs in cyclic face order";
    input Integer maxFaceVerticesB "Capacity of the largest face";
    input Real faceNormalsB[size(faceOffsetsB,1)-1,3];
    input Real featureA[3,3];
    input Real featureB[3,3];
    input Real witnessA[3] "Penetration witness on A";
    input Real witnessB[3] "Penetration witness on B";
    input Real penetrationNormal[3];
    input Real gap;
    output Real points[4,3];
    output Real normal[3];
    output Real gaps[4];
    output Integer count;
  protected
    Real direction[3] = witnessB - witnessA "From the witness on A to the witness on B";
    Integer idA[3];
    Integer idB[3];
    Integer dimA;
    Integer dimB;
    Real incidentA[size(faceOffsetsA,1)-1];
    Real incidentB[size(faceOffsetsB,1)-1];
    Integer faceA;
    Integer faceB;
    Integer edgeOnA;
    Integer edgeOnB;
    Real endsA[max(1,size(faceOffsetsA,1)-1),3];
    Real endsB[max(1,size(faceOffsetsB,1)-1),3];
    Integer edgeCount;
    Real clippedA[4,3];
    Real clippedB[4,3];
    Integer clippedCount;
    Boolean edgeBFirst;
    Boolean tryEdgeB;
  algorithm
    points := zeros(4,3);
    points[1,:] := 0.5*(witnessA+witnessB);
    normal := penetrationNormal;
    gaps := zeros(4);
    gaps[1] := gap;
    count := 1;
    idA := distinctVertices(verticesA,featureA);
    idB := distinctVertices(verticesB,featureB);
    assert(idA[1] > 0 and idB[1] > 0,"EPA features must resolve to vertices of both hulls");
    dimA := sum({if idA[i] > 0 then 1 else 0 for i in 1:3});
    dimB := sum({if idB[i] > 0 then 1 else 0 for i in 1:3});
    incidentA := packedIncidentFaces(faceOffsetsA,faceVerticesA,idA,dimA);
    incidentB := packedIncidentFaces(faceOffsetsB,faceVerticesB,idB,dimB);
    (faceA,faceB) := opposingFaces(faceNormalsA,incidentA,faceNormalsB,incidentB,faceTolerance,direction);
    edgeOnA := 0;
    edgeOnB := 0;
    endsA := zeros(size(endsA,1),3);
    endsB := zeros(size(endsB,1),3);
    edgeCount := 0;
    if faceA == 0 then
      // Try the edge of the lower-dimensional feature first, as MuJoCo 4.1 does.
      edgeBFirst := (dimB < dimA or sum(incidentB) == 0) and dimB < 3 and sum(incidentA) > 0;
      for attempt in 1:2 loop
        tryEdgeB := if attempt == 1 then edgeBFirst else not edgeBFirst;
        if not tryEdgeB and dimA < 3 and sum(incidentB) > 0 then
          (endsA,edgeCount) := packedIncidentEdges(verticesA,faceOffsetsA,faceVerticesA,incidentA,idA,dimA);
          (faceB,edgeOnA) := faceAndEdge(faceNormalsB,incidentB,verticesA[idA[1],:],endsA,edgeCount,edgeTolerance,direction);
        elseif tryEdgeB and dimB < 3 and sum(incidentA) > 0 then
          (endsB,edgeCount) := packedIncidentEdges(verticesB,faceOffsetsB,faceVerticesB,incidentB,idB,dimB);
          (faceA,edgeOnB) := faceAndEdge(faceNormalsA,incidentA,verticesB[idB[1],:],endsB,edgeCount,edgeTolerance,-direction);
        end if;
        if edgeOnA > 0 or edgeOnB > 0 then
          break;
        end if;
      end for;
    end if;
    clippedA := zeros(4,3);
    clippedB := zeros(4,3);
    clippedCount := 0;
    if edgeOnA > 0 then
      (clippedB,clippedA,gaps,clippedCount) := clip(packedPolygon(verticesB,faceOffsetsB,faceVerticesB,faceB,maxFaceVerticesB),
        faceOffsetsB[faceB+1]-faceOffsetsB[faceB],{verticesA[idA[1],:],endsA[edgeOnA,:]},2,faceNormalsB[faceB,:]);
      normal := -faceNormalsB[faceB,:];
    elseif edgeOnB > 0 then
      (clippedA,clippedB,gaps,clippedCount) := clip(packedPolygon(verticesA,faceOffsetsA,faceVerticesA,faceA,maxFaceVerticesA),
        faceOffsetsA[faceA+1]-faceOffsetsA[faceA],{verticesB[idB[1],:],endsB[edgeOnB,:]},2,faceNormalsA[faceA,:]);
      normal := faceNormalsA[faceA,:];
    elseif faceA > 0 then
      (clippedA,clippedB,gaps,clippedCount) := clip(packedPolygon(verticesA,faceOffsetsA,faceVerticesA,faceA,maxFaceVerticesA),
        faceOffsetsA[faceA+1]-faceOffsetsA[faceA],
        packedPolygon(verticesB,faceOffsetsB,faceVerticesB,faceB,maxFaceVerticesB),faceOffsetsB[faceB+1]-faceOffsetsB[faceB],
        faceNormalsA[faceA,:],witnessNormal=-faceNormalsB[faceB,:]);
      normal := -faceNormalsB[faceB,:];
    end if;
    if clippedCount > 0 then
      points := 0.5*(clippedA+clippedB);
      count := clippedCount;
    else
      normal := penetrationNormal;
      gaps := zeros(4);
      gaps[1] := gap;
    end if;
  end hullHullFromFeatures;

protected
  function packedIncidentFaces
    input Integer offsets[:];
    input Integer vertices[:];
    input Integer feature[3];
    input Integer dimension;
    output Real incident[size(offsets,1)-1];
  protected
    Integer matches;
    Integer slot;
  algorithm
    for face in 1:size(incident,1) loop
      matches := 0;
      slot := offsets[face];
      while slot < offsets[face+1] loop
        for i in 1:3 loop
          if i > dimension then
            break;
          end if;
          if vertices[slot] == feature[i] then
            matches := matches + 1;
          end if;
        end for;
        slot := slot+1;
      end while;
      incident[face] := if matches == dimension then 1 else 0;
    end for;
  end packedIncidentFaces;

  function packedIncidentEdges
    input Real vertices[:,3];
    input Integer offsets[:];
    input Integer indices[:];
    input Real incident[size(offsets,1)-1];
    input Integer feature[3];
    input Integer dimension;
    output Real ends[max(1,size(incident,1)),3];
    output Integer count;
  protected
    Integer previous;
  algorithm
    ends := zeros(size(ends,1),3);
    count := 0;
    if dimension == 2 then
      ends[1,:] := vertices[feature[2],:];
      count := 1;
      return;
    end if;
    for face in 1:size(incident,1) loop
      if incident[face] > 0.5 then
        previous := previousCorner(indices, offsets[face], offsets[face+1]-1, feature[1]);
        if previous > 0 then
          count := count+1;
          ends[count,:] := vertices[indices[previous],:];
        end if;
      end if;
    end for;
  end packedIncidentEdges;

  function previousCorner
    "The corner before vertex in the polygon ring[first:last], or 0 if the polygon does not hold it"
    input Integer ring[:];
    input Integer first;
    input Integer last;
    input Integer vertex;
    output Integer previous = 0;
  protected
    Integer slot = first;
  algorithm
    // As meshEdgeNormals in MuJoCo 4.1.0: an edge at a vertex runs to the
    // corner before it in the counterclockwise polygon.
    while slot <= last loop
      if ring[slot] == vertex then
        previous := if slot > first then slot-1 else last;
        return;
      end if;
      slot := slot+1;
    end while;
  end previousCorner;

  function packedPolygon
    input Real vertices[:,3];
    input Integer offsets[:];
    input Integer indices[:];
    input Integer face;
    input Integer capacity;
    output Real polygon[capacity,3];
  protected
    Integer count;
  algorithm
    count := offsets[face+1]-offsets[face];
    assert(count <= capacity,"Convex face exceeds its polygon capacity");
    polygon := zeros(capacity,3);
    for i in 1:capacity loop
      if i > count then
        break;
      end if;
      polygon[i,:] := vertices[indices[offsets[face+1]-i],:];
    end for;
  end packedPolygon;

  function distinctVertices
    input Real vertices[:, 3];
    input Real feature[3, 3];
    output Integer id[3];
  protected
    Integer match;
    Integer count;
  algorithm
    id := fill(0, 3);
    count := 0;
    for j in 1:3 loop
      match := 0;
      for i in 1:size(vertices, 1) loop
        if max(abs(vertices[i,:] - feature[j,:])) == 0 then
          match := i;
          break;
        end if;
      end for;
      if match == 0 then
        id := fill(0, 3);
        break;
      end if;
      if match <> id[1] and match <> id[2] then
        count := count + 1;
        id[count] := match;
      end if;
    end for;
  end distinctVertices;

  function incidentFaces
    input Integer vertex[:, :];
    input Integer faceSize[size(vertex, 1)];
    input Integer feature[3];
    input Integer count;
    output Real matching[size(vertex, 1)];
  protected
    Boolean found;
  algorithm
    matching := ones(size(vertex, 1));
    for i in 1:size(vertex, 1) loop
      for j in 1:3 loop
        if j > count then
          break;
        end if;
        found := false;
        for k in 1:size(vertex, 2) loop
          if k > faceSize[i] then
            break;
          end if;
          if vertex[i,k] == feature[j] then
            found := true;
            break;
          end if;
        end for;
        if not found then
          matching[i] := 0;
          break;
        end if;
      end for;
    end for;
  end incidentFaces;

  function opposingFaces "Pick the most nearly opposed pair of faces that face the penetration direction"
    input Real normalsA[:, 3];
    input Real facesA[size(normalsA, 1)];
    input Real normalsB[:, 3];
    input Real facesB[size(normalsB, 1)];
    input Real tolerance;
    input Real direction[3] "From the witness on A to the witness on B";
    output Integer faceA;
    output Integer faceB;
  protected
    Real directionTolerance = edgeTolerance * sqrt(direction * direction);
    Real best;
    Real alignment;
  algorithm
    faceA := 0;
    faceB := 0;
    best := -tolerance;
    for i in 1:size(normalsA, 1) loop
      if facesA[i] > 0.5 and normalsA[i,:] * direction < -directionTolerance then
        for j in 1:size(normalsB, 1) loop
          if facesB[j] > 0.5 and normalsB[j,:] * direction > directionTolerance then
            alignment := normalsA[i,:] * normalsB[j,:];
            if alignment < best then
              best := alignment;
              faceA := i;
              faceB := j;
            end if;
          end if;
        end for;
      end if;
    end for;
  end opposingFaces;

  function boxIncidentEdges
    input Real vertices[8, 3];
    input Integer feature[3];
    input Integer dimension;
    output Real ends[3, 3];
    output Integer count;
  protected
    constant Integer strides[3] = {1, 2, 4};
    Integer next;
  algorithm
    ends := zeros(3, 3);
    count := if dimension == 1 then 3 else 1;
    if dimension == 2 then
      ends[1,:] := vertices[feature[2],:];
    else
      for i in 1:3 loop
        next := feature[1] + (if mod(div(feature[1] - 1, strides[i]), 2) == 0 then strides[i] else -strides[i]);
        ends[i,:] := vertices[next,:];
      end for;
    end if;
  end boxIncidentEdges;

  function meshIncidentEdges
    input Real vertices[:, 3];
    input Integer faceVertices[:, :];
    input Integer sizes[size(faceVertices, 1)];
    input Real faces[size(faceVertices, 1)];
    input Integer feature[3];
    input Integer dimension;
    output Real ends[max(1, size(faceVertices, 1)), 3];
    output Integer count;
  protected
    Integer previous;
  algorithm
    ends := zeros(size(ends, 1), 3);
    count := 0;
    if dimension == 2 then
      ends[1,:] := vertices[feature[2],:];
      count := 1;
    else
      for i in 1:size(faceVertices, 1) loop
        if faces[i] > 0.5 then
          previous := previousCorner(faceVertices[i,:], 1, sizes[i], feature[1]);
          if previous > 0 then
            count := count + 1;
            ends[count,:] := vertices[faceVertices[i,previous],:];
          end if;
        end if;
      end for;
    end if;
  end meshIncidentEdges;

  function faceAndEdge "Find a face that faces the direction and lies along an incident edge"
    input Real normals[:, 3];
    input Real faces[size(normals, 1)];
    input Real start[3];
    input Real ends[:, 3];
    input Integer activeEdges;
    input Real tolerance;
    input Real direction[3] "Faces must point along this direction";
    output Integer face;
    output Integer edge;
  protected
    constant Real minimumValue = 1e-15;
    Real axis[3];
    Real length;
  algorithm
    face := 0;
    edge := 0;
    for i in 1:size(normals, 1) loop
      if faces[i] > 0.5 and normals[i,:] * direction > minimumValue then
        for j in 1:size(ends, 1) loop
          if j > activeEdges then
            break;
          end if;
          axis := ends[j,:] - start;
          length := sqrt(axis * axis);
          if length > 0 and abs(normals[i,:] * axis) < tolerance * length then
            face := i;
            edge := j;
            break;
          end if;
        end for;
      end if;
      if face > 0 then
        break;
      end if;
    end for;
  end faceAndEdge;

  function polygonVertices
    input Real vertices[:, 3];
    input Integer indices[:];
    input Integer count;
    output Real polygon[size(indices, 1), 3];
  algorithm
    polygon := zeros(size(indices, 1), 3);
    for i in 1:size(indices, 1) loop
      if i > count then
        break;
      end if;
      polygon[i,:] := vertices[indices[i],:];
    end for;
  end polygonVertices;

  function clipHalfSpace "Clip an ordered convex feature against one inward-facing plane"
    input Real polygon[:, 3];
    input Integer active;
    input Real origin[3];
    input Real inward[3];
    input Real tolerance;
    output Real clipped[size(polygon, 1), 3];
    output Integer count;
  protected
    Real point[3];
    Real nextPoint[3];
    Real distance;
    Real nextDistance;
    Real t;
    Boolean inside;
    Boolean nextInside;
    Integer next;
  algorithm
    clipped := zeros(size(polygon, 1), 3);
    count := 0;
    for i in 1:size(polygon, 1) loop
      if i > active then
        break;
      end if;
      next := if i < active then i + 1 else 1;
      point := polygon[i,:];
      nextPoint := polygon[next,:];
      distance := (point - origin) * inward;
      nextDistance := (nextPoint - origin) * inward;
      inside := distance >= -tolerance;
      nextInside := nextDistance >= -tolerance;
      if inside <> nextInside then
        t := distance / (distance - nextDistance);
        if t >= 0 and t <= 1 then
          count := count + 1;
          clipped[count,:] := point + t * (nextPoint - point);
        end if;
      end if;
      if nextInside then
        count := count + 1;
        clipped[count,:] := nextPoint;
      end if;
    end for;
  end clipHalfSpace;

  function chooseContacts "Keep a large quadrilateral, the extremes of a clipped edge, or every vertex"
    input Real polygon[:, 3];
    input Integer active;
    input Boolean incidentEdge;
    output Integer indices[4];
    output Integer count;
  protected
    Integer capacity = size(polygon, 1);
    Integer b;
    Integer c;
    Integer d;
    Integer candidate;
    Real delta[3];
    Real measure;
    Real best;
  algorithm
    indices := {1, 2, 3, 4};
    count := min(4, active);
    if active > 4 then
      // Grow a quadrilateral by advancing its corners while the area increases (MuJoCo hull4).
      // Every advance strictly increases the area, so no corner tuple repeats: for one first
      // corner, c and b each advance fewer than active times in a row, and the
      // other three corners take fewer than active^3 distinct values in all.
      b := 1;
      c := 2;
      d := 3;
      best := quadArea(polygon, 0, b, c, d);
      for a in 0:capacity - 1 loop
        if a >= active then
          break;
        end if;
        for growth in 1:capacity*capacity*capacity + 1 loop
          candidate := mod(d + 1, active);
          measure := quadArea(polygon, a, b, c, candidate);
          if measure <= best then
            break;
          end if;
          d := candidate;
          best := measure;
          indices := {a + 1, b + 1, c + 1, d + 1};
          for step in 1:capacity loop
            candidate := mod(c + 1, active);
            measure := quadArea(polygon, a, b, candidate, d);
            if measure <= best then
              break;
            end if;
            c := candidate;
            best := measure;
            indices := {a + 1, b + 1, c + 1, d + 1};
          end for;
          for step in 1:capacity loop
            candidate := mod(b + 1, active);
            measure := quadArea(polygon, a, candidate, c, d);
            if measure <= best then
              break;
            end if;
            b := candidate;
            best := measure;
            indices := {a + 1, b + 1, c + 1, d + 1};
          end for;
        end for;
        if b == a then
          b := mod(b + 1, active);
          if c == b then
            c := mod(c + 1, active);
            if d == c then
              d := mod(d + 1, active);
            end if;
          end if;
        end if;
      end for;
    elseif incidentEdge and active > 2 then
      count := 2;
      best := -1;
      for i in 1:capacity loop
        if i >= active then
          break;
        end if;
        for j in i + 1:capacity loop
          if j > active then
            break;
          end if;
          delta := polygon[j,:] - polygon[i,:];
          measure := delta * delta;
          if measure > best then
            best := measure;
            indices[1:2] := {i, j};
          end if;
        end for;
      end for;
    end if;
  end chooseContacts;

  function quadArea "Area of the quadrilateral through four zero-based polygon corners, from its diagonals"
    input Real polygon[:, 3];
    input Integer a;
    input Integer b;
    input Integer c;
    input Integer d;
    output Real area;
  protected
    Real diagonals[3];
  algorithm
    diagonals := cross(polygon[a + 1,:] - polygon[c + 1,:], polygon[b + 1,:] - polygon[d + 1,:]);
    area := 0.5 * sqrt(diagonals * diagonals);
  end quadArea;
  annotation(Documentation(info="<html>
<p>A single closest pair can miss the extent of a contact patch. Supply a reference face
and an incident feature in the same frame.
<a href=\"modelica://Rumoca.Collision.ConvexManifold.clipWithArea\">clipWithArea</a>
returns up to four witness pairs. Its area measures the projected overlap before gap
filtering and reduction, so it can differ from the area spanned by the returned
points.</p>
</html>"));
end ConvexManifold;
