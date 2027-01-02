// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
package ConvexPolytope "Finite convex queries with separate witness points"
  function boxVertices "Corners of an oriented box in the query frame"
    input Real origin[3];
    input Real rotation[3, 3] "Box-to-query rotation";
    input Real halfExtent[3];
    output Real vertices[8, 3];
  protected
    constant Real signs[8, 3] = [1, 1, 1; -1, 1, 1; 1, -1, 1; -1, -1, 1;
      1, 1, -1; -1, 1, -1; 1, -1, -1; -1, -1, -1];
  algorithm
    for i in 1:8 loop
      vertices[i,:] := origin + rotation * (signs[i,:] .* halfExtent);
    end for;
  end boxVertices;

  function distance "Nonnegative separation, with zero for touching or overlapping polytopes"
    input Real verticesA[:, 3] "Points defining the first convex hull, in the query frame";
    input Real verticesB[:, 3] "Points defining the second convex hull, in the same frame";
    input Real centerDifference[3] "Initial search hint, typically center A minus center B";
    input Real tolerance = 1e-12 "Absolute tolerance in query length units";
    input Integer maxIterations = 35;
    output Real gap;
    output Real pointA[3] "Witness on the first hull";
    output Real pointB[3] "Witness on the second hull";
    output Boolean converged "True if the requested tolerance was certified";
  protected
    Real simplexA[4, 3];
    Real simplexB[4, 3];
    Integer count;
    Real normal[3];
  algorithm
    (gap, pointA, pointB, converged, simplexA, simplexB, count, normal) :=
      gjk(verticesA, verticesB, centerDifference, tolerance, maxIterations);
    annotation(Documentation(info="<html>
<p>Computes the distance to the origin in the Minkowski difference using
the Gilbert–Johnson–Keerthi algorithm. Both witness points are reconstructed
using the same simplex weights. The support search accepts points in any
order and also handles lower-dimensional hulls.</p>
<p><a href='https://doi.org/10.1109/56.2083'>Gilbert, Johnson, and Keerthi (1988)</a>
describes the method. The simplex projections use signed areas and volumes
as in <a href='https://doi.org/10.1145/3072959.3083724'>Montanari, Petrinic, and Barbieri (2017)</a>.</p>
</html>"));
  end distance;

  function signedDistance "Signed convex gap using GJK followed by expanding polytope penetration recovery"
    input Real verticesA[:, 3] "Points defining the first convex hull";
    input Real verticesB[:, 3] "Points defining the second convex hull in the same frame";
    input Real centerDifference[3] "Initial search hint, typically center A minus center B";
    input Real tolerance = 1e-12 "Absolute stopping tolerance in query length units";
    input Integer maxIterations = 35 "Separate limits for distance and penetration recovery";
    output Real gap "Negative for penetration";
    output Real pointA[3] "Witness on the first hull";
    output Real pointB[3] "Witness on the second hull";
    output Real normal[3] "Unit normal from B to A, or zero for an indeterminate touching normal";
    output Boolean converged "True if a finite witness pair met the stopping tolerance";
  protected
    Real featureA[3, 3];
    Real featureB[3, 3];
  algorithm
    (gap, pointA, pointB, normal, converged, featureA, featureB) :=
      signedDistanceWithFeatures(verticesA, verticesB, centerDifference, tolerance, maxIterations);
    annotation(Documentation(info="<html>
<p>The returned normal satisfies <code>pointA - pointB = gap * normal</code>
to the query tolerance. This query returns one witness pair.
The iteration limit can be increased for poorly conditioned hulls.</p>
<p>See <a href='https://graphics.stanford.edu/courses/cs468-01-fall/Papers/van-den-bergen.pdf'>van den Bergen (2001)</a>
for the expanding polytope algorithm used to recover penetration witnesses.</p>
</html>"));
  end signedDistance;

  function contact "Find penetration witnesses, or certify that the shapes are separated"
    input Real verticesA[:, 3];
    input Real verticesB[:, 3];
    input Real centerDifference[3];
    input Real tolerance = 1e-12;
    input Integer maxIterations = 35;
    output Real gap "Signed penetration, or a positive lower bound on separation";
    output Real pointA[3] "Contact witness when gap is negative";
    output Real pointB[3] "Contact witness when gap is negative";
    output Real normal[3] "Normal from B to A, or a separating direction";
    output Boolean converged;
  protected
    Real featureA[3, 3];
    Real featureB[3, 3];
  algorithm
    (gap, pointA, pointB, normal, converged, featureA, featureB) :=
      signedDistanceWithFeatures(verticesA, verticesB, centerDifference, tolerance, maxIterations,
        requireSeparationDistance = false);
    annotation(Documentation(info="<html>
<p>A positive gap can be a lower bound on separation. Use
<a href=\"modelica://Rumoca.Collision.ConvexPolytope.distance\">distance</a> if the
actual clearance matters. For a converged negative gap the two witnesses lie on their
respective hulls and the normal points from B to A. The centre difference is a search
hint, usually A minus B.</p>
</html>"));
  end contact;

  function signedDistanceWithFeatures "Also return the two supporting features for manifold clipping"
    input Real verticesA[:, 3];
    input Real verticesB[:, 3];
    input Real centerDifference[3];
    input Real tolerance = 1e-12;
    input Integer maxIterations = 35;
    input Boolean requireSeparationDistance = true "Compute an exact closest pair when the hulls are separated";
    input Real shapeA[7] = {0, 0, 0, 0, 0, 0, -2} "Collision.axialSolidSupport descriptor of A, or kind -2 for the hull of verticesA";
    input Real rotationA[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}} "Rotation from A's solid frame to the query frame";
    input Real originA[3] = {0, 0, 0} "Origin of A's solid frame in the query frame";
    input Real shapeB[7] = {0, 0, 0, 0, 0, 0, -2} "Descriptor of B, or kind -2 for the hull of verticesB";
    input Real rotationB[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}};
    input Real originB[3] = {0, 0, 0};
    input Integer vertexCountA = size(verticesA, 1) "Active vertex prefix of A";
    input Integer vertexCountB = size(verticesB, 1) "Active vertex prefix of B";
    output Real gap;
    output Real pointA[3];
    output Real pointB[3];
    output Real normal[3];
    output Boolean converged;
    output Real featureA[3, 3] "EPA support vertices from A, with repeats for an edge or vertex";
    output Real featureB[3, 3] "EPA support vertices from B, with repeats for an edge or vertex";
  protected
    Real simplexA[4, 3];
    Real simplexB[4, 3];
    Integer count;
  algorithm
    (gap, pointA, pointB, converged, simplexA, simplexB, count, normal) :=
      gjk(verticesA, verticesB, centerDifference, tolerance, maxIterations, requireSeparationDistance,
        shapeA, rotationA, originA, shapeB, rotationB, originB, vertexCountA, vertexCountB);
    featureA := zeros(3, 3);
    featureB := zeros(3, 3);
    if converged and gap == 0 and count > 1 then
      (gap, pointA, pointB, normal, converged, featureA, featureB) :=
        epa(verticesA, verticesB, simplexA, simplexB, count, pointA, pointB, tolerance,
          maxIterations, shapeA, rotationA, originA, shapeB, rotationB, originB, vertexCountA, vertexCountB);
    end if;
  end signedDistanceWithFeatures;

protected
  function supportVertex "Select an extreme vertex, preferring the previous support on a tie"
    input Real vertices[:, 3];
    input Real direction[3];
    input Integer previous;
    input Integer vertexCount;
    output Integer index;
  protected
    Real projection;
    Real best;
  algorithm
    index := previous;
    best := direction * vertices[index,:];
    for i in 1:size(vertices, 1) loop
      if i > vertexCount then
        break;
      end if;
      projection := direction * vertices[i,:];
      if projection > best then
        index := i;
        best := projection;
      end if;
    end for;
  end supportVertex;

  function segmentWeights "Barycentric coordinates of the nearest segment point"
    input Real a[3];
    input Real b[3];
    output Real weights[2];
  protected
    Real edge[3];
    Real edgeSquared;
    Real fraction;
  algorithm
    edge := b - a;
    edgeSquared := edge * edge;
    fraction := if edgeSquared > 0 then min(1, max(0, -(a * edge) / edgeSquared)) else 0;
    weights := {1 - fraction, fraction};
  end segmentWeights;

  function triangleWeights "Project onto the triangle, including its edges and vertices"
    input Real points[3, 3];
    output Real weights[3];
  protected
    Real normal[3];
    Real normalSquared;
    Real signedArea[3];
    Real candidate[2];
    Real projected[3];
    Real squared;
    Real best;
    Integer next;
  algorithm
    normal := cross(points[2,:] - points[1,:], points[3,:] - points[1,:]);
    normalSquared := normal * normal;
    signedArea := {cross(points[2,:], points[3,:]) * normal,
      cross(points[3,:], points[1,:]) * normal, cross(points[1,:], points[2,:]) * normal};
    if normalSquared > 0 and min(signedArea) >= 0 then
      weights := signedArea / sum(signedArea);
      return;
    end if;
    weights := {1, 0, 0};
    best := points[1,:] * points[1,:];
    for i in 1:3 loop
      next := if i < 3 then i + 1 else 1;
      candidate := segmentWeights(points[i,:], points[next,:]);
      projected := candidate[1] * points[i,:] + candidate[2] * points[next,:];
      squared := projected * projected;
      if squared < best then
        weights := zeros(3);
        weights[i] := candidate[1];
        weights[next] := candidate[2];
        best := squared;
      end if;
    end for;
  end triangleWeights;

  function simplexWeights "Project the origin onto the current simplex"
    input Real points[4, 3];
    input Integer count;
    output Real weights[4];
  protected
    constant Integer faces[4, 3] = [2, 3, 4; 1, 4, 3; 1, 2, 4; 1, 3, 2];
    Real face[3, 3];
    Real signedVolume[4];
    Real volume;
    Real candidate[3];
    Real projected[3];
    Real squared;
    Real best;
  algorithm
    weights := zeros(4);
    if count == 1 then
      weights[1] := 1;
    elseif count == 2 then
      weights[1:2] := segmentWeights(points[1,:], points[2,:]);
    elseif count == 3 then
      weights[1:3] := triangleWeights(points[1:3,:]);
    else
      for i in 1:4 loop
        signedVolume[i] := points[faces[i,1],:] *
          cross(points[faces[i,2],:], points[faces[i,3],:]);
      end for;
      volume := sum(signedVolume);
      if (volume > 0 and min(signedVolume) >= 0) or (volume < 0 and max(signedVolume) <= 0) then
        weights := signedVolume / volume;
      else
        weights[1] := 1;
        best := points[1,:] * points[1,:];
        for i in 1:4 loop
          for j in 1:3 loop
            face[j,:] := points[faces[i,j],:];
          end for;
          candidate := triangleWeights(face);
          projected := candidate * face;
          squared := projected * projected;
          if squared < best then
            best := squared;
            weights := zeros(4);
            for j in 1:3 loop
              weights[faces[i,j]] := candidate[j];
            end for;
          end if;
        end for;
      end if;
    end if;
  end simplexWeights;

  function shapeSupport "Extreme point of a vertex hull, or of a sphere, box or cylinder placed in the query frame"
    input Real vertices[:, 3];
    input Real shape[7] "Collision.axialSolidSupport descriptor, or kind -2 for a vertex hull swept by radius shape[4]";
    input Real rotation[3, 3] "Rotation from the solid's frame to the query frame";
    input Real origin[3] "Origin of the solid's frame in the query frame";
    input Real direction[3];
    input Integer previous "Previous hull vertex, kept on a tie";
    input Integer vertexCount;
    output Integer index "Hull vertex, or previous for a solid";
    output Real point[3];
  protected
    Integer kind;
    Real local[3];
    Real length;
  algorithm
    kind := integer(shape[7]);
    if kind == -2 then
      index := supportVertex(vertices, direction, previous, vertexCount);
      length := sqrt(direction*direction);
      point := vertices[index,:] + (if shape[4] > 0 and length > 0 then (shape[4]/length)*direction else zeros(3));
    else
      assert(shape[7] == kind and kind >= -1 and kind <= 3,
        "Unknown convex shape kind " + String(shape[7]) + ": expected -2 (vertex hull), -1 (sphere), 0 (box) or 1, 2, 3 (cylinder axis)");
      index := previous;
      local := transpose(rotation) * direction;
      length := sqrt(local * local);
      point := origin + rotation * Collision.axialSolidSupport(shape, if length > 0 then local / length else {1, 0, 0});
    end if;
  end shapeSupport;

  function gjk "Find convex distance and retain the last simplex for penetration recovery"
    input Real verticesA[:, 3];
    input Real verticesB[:, 3];
    input Real centerDifference[3];
    input Real tolerance;
    input Integer maxIterations;
    input Boolean requireSeparationDistance = true;
    input Real shapeA[7] = {0, 0, 0, 0, 0, 0, -2} "Collision.axialSolidSupport descriptor of A, or kind -2 for the hull of verticesA";
    input Real rotationA[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}} "Rotation from A's solid frame to the query frame";
    input Real originA[3] = {0, 0, 0} "Origin of A's solid frame in the query frame";
    input Real shapeB[7] = {0, 0, 0, 0, 0, 0, -2} "Descriptor of B, or kind -2 for the hull of verticesB";
    input Real rotationB[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}};
    input Real originB[3] = {0, 0, 0};
    input Integer vertexCountA = size(verticesA, 1);
    input Integer vertexCountB = size(verticesB, 1);
    output Real gap;
    output Real pointA[3];
    output Real pointB[3];
    output Boolean converged;
    output Real simplexA[4, 3];
    output Real simplexB[4, 3];
    output Integer count;
    output Real normal[3];
  protected
    Real nearest[3];
    Real support[3];
    Real supportA[3];
    Real supportB[3];
    Real points[4, 3];
    Real weights[4];
    Real lastGap;
    Real separatingProjection;
    Integer indexA;
    Integer indexB;
    Integer nextCount;
  algorithm
    assert(vertexCountA > 0 and vertexCountA <= size(verticesA, 1) and
      vertexCountB > 0 and vertexCountB <= size(verticesB, 1) and tolerance > 0 and maxIterations > 0,
      "Convex distance requires valid nonempty vertex prefixes and positive stopping limits");
    nearest := if centerDifference * centerDifference > 0 then centerDifference else {1, 0, 0};
    indexA := 1;
    indexB := 1;
    simplexA := zeros(4, 3);
    simplexB := zeros(4, 3);
    pointA := verticesA[1,:];
    pointB := verticesB[1,:];
    gap := 0;
    count := 0;
    normal := zeros(3);
    converged := false;
    for iteration in 1:maxIterations loop
      (indexA, supportA) := shapeSupport(verticesA, shapeA, rotationA, originA, -nearest, indexA, vertexCountA);
      (indexB, supportB) := shapeSupport(verticesB, shapeB, rotationB, originB, nearest, indexB, vertexCountB);
      support := supportA - supportB;
      lastGap := sqrt(nearest * nearest);
      separatingProjection := nearest * support;
      if not requireSeparationDistance and separatingProjection > tolerance * lastGap then
        gap := separatingProjection / lastGap;
        normal := nearest / lastGap;
        pointA := zeros(3);
        pointB := zeros(3);
        converged := true;
        return;
      end if;
      // The support plane supplies a lower bound on the true distance.
      if count > 0 and nearest * (nearest - support) <= tolerance * lastGap then
        converged := true;
        return;
      end if;
      simplexA[count + 1,:] := supportA;
      simplexB[count + 1,:] := supportB;
      points := simplexA - simplexB;
      weights := simplexWeights(points, count + 1);
      pointA := weights * simplexA;
      pointB := weights * simplexB;
      nearest := weights * points;
      gap := sqrt(nearest * nearest);
      nextCount := 0;
      for i in 1:count + 1 loop
        if weights[i] > 0 then
          nextCount := nextCount + 1;
          simplexA[nextCount,:] := simplexA[i,:];
          simplexB[nextCount,:] := simplexB[i,:];
        end if;
      end for;
      count := nextCount;
      if count == 4 or gap <= tolerance then
        gap := 0;
        normal := zeros(3);
        converged := true;
        return;
      end if;
      normal := nearest / gap;
    end for;
  end gjk;

  function seedPolytope "Add orthogonal support samples to complete a segment or triangle"
    input Real verticesA[:, 3];
    input Real verticesB[:, 3];
    input Real simplexA[4, 3];
    input Real simplexB[4, 3];
    input Integer simplexCount;
    input Real shapeA[7] = {0, 0, 0, 0, 0, 0, -2} "Collision.axialSolidSupport descriptor of A, or kind -2 for the hull of verticesA";
    input Real rotationA[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}} "Rotation from A's solid frame to the query frame";
    input Real originA[3] = {0, 0, 0} "Origin of A's solid frame in the query frame";
    input Real shapeB[7] = {0, 0, 0, 0, 0, 0, -2} "Descriptor of B, or kind -2 for the hull of verticesB";
    input Real rotationB[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}};
    input Real originB[3] = {0, 0, 0};
    input Integer vertexCountA;
    input Integer vertexCountB;
    output Real seedA[5, 3];
    output Real seedB[5, 3];
    output Integer seedCount;
  protected
    constant Real c = -0.5;
    constant Real s = sqrt(3) / 2;
    Real supportA[3];
    Real supportB[3];
    Real edge[3];
    Real normal[3];
    Real tangent[3];
    Real axis[3];
    Real directions[3, 3];
    Integer axisIndex;
    Integer indexA;
    Integer indexB;
  algorithm
    seedA := cat(1, simplexA, zeros(1, 3));
    seedB := cat(1, simplexB, zeros(1, 3));
    seedCount := simplexCount;
    directions := zeros(3, 3);
    edge := (simplexA[2,:] - simplexB[2,:]) - (simplexA[1,:] - simplexB[1,:]);
    if simplexCount == 2 then
      axisIndex := 1;
      for i in 2:3 loop
        if abs(edge[i]) < abs(edge[axisIndex]) then
          axisIndex := i;
        end if;
      end for;
      axis := zeros(3);
      axis[axisIndex] := 1;
      normal := cross(edge, axis);
      tangent := cross(edge, normal) / sqrt(edge * edge);
      directions := {normal, c * normal + s * tangent, c * normal - s * tangent};
      seedCount := 5;
    elseif simplexCount == 3 then
      normal := cross(edge, (simplexA[3,:] - simplexB[3,:]) - (simplexA[1,:] - simplexB[1,:]));
      directions[1,:] := normal;
      directions[2,:] := -normal;
      seedCount := 5;
    end if;
    indexA := 1;
    indexB := 1;
    for i in 1:3 loop
      if simplexCount + i > seedCount then
        break;
      end if;
      (indexA, supportA) := shapeSupport(verticesA, shapeA, rotationA, originA, directions[i,:], indexA, vertexCountA);
      (indexB, supportB) := shapeSupport(verticesB, shapeB, rotationB, originB, -directions[i,:], indexB, vertexCountB);
      seedA[simplexCount + i,:] := supportA;
      seedB[simplexCount + i,:] := supportB;
    end for;
  end seedPolytope;

  function initialTetrahedron "Select a nondegenerate tetrahedron and orient its faces"
    input Real points[5, 3];
    input Integer seedCount;
    output Integer faces[4, 3];
    output Integer remainder "An unused fifth vertex, or zero";
    output Boolean valid;
  protected
    constant Integer ordering[4, 3] = [1, 2, 3; 1, 4, 2; 2, 4, 3; 3, 4, 1];
    Integer candidates[4];
    Integer selected[4];
    Integer count;
    Real volume;
    Real bestVolume;
  algorithm
    selected := {1, 2, 3, 4};
    remainder := 0;
    bestVolume := 0;
    for omitted in 1:5 loop
      if seedCount == 5 or omitted == 5 then
        candidates := fill(0, 4);
        count := 0;
        for i in 1:5 loop
          if i <> omitted then
            count := count + 1;
            candidates[count] := i;
          end if;
        end for;
        volume := (points[candidates[4],:] - points[candidates[1],:]) *
          cross(points[candidates[2],:] - points[candidates[1],:],
            points[candidates[3],:] - points[candidates[1],:]);
        if abs(volume) > abs(bestVolume) then
          selected := candidates;
          bestVolume := volume;
          remainder := if seedCount == 5 then omitted else 0;
        end if;
      end if;
    end for;
    for i in 1:4 loop
      for j in 1:3 loop
        faces[i,j] := selected[ordering[i, if bestVolume > 0 then 4 - j else j]];
      end for;
    end for;
    valid := bestVolume <> 0;
  end initialTetrahedron;

  function extendHull "Replace visible triangles with the triangles along their boundary"
    input Real points[:, 3];
    input Integer oldFaces[:, 3];
    input Integer oldCount;
    input Integer newVertex;
    output Integer faces[size(oldFaces, 1), 3];
    output Integer count;
    output Boolean added;
  protected
    Integer edges[3 * size(oldFaces, 1), 2];
    Integer edgeCount;
    Integer row[3];
    Integer edgeA;
    Integer edgeB;
    Integer reverse;
    Real normal[3];
  algorithm
    faces := oldFaces;
    count := 0;
    edges := fill(0, size(edges, 1), 2);
    edgeCount := 0;
    for i in 1:size(oldFaces, 1) loop
      if i > oldCount then
        break;
      end if;
      row := oldFaces[i,:];
      normal := cross(points[row[2],:] - points[row[1],:], points[row[3],:] - points[row[1],:]);
      if normal * (points[newVertex,:] - points[row[1],:]) > 0 then
        for e in 1:3 loop
          edgeA := row[e];
          edgeB := row[if e < 3 then e + 1 else 1];
          reverse := 0;
          for j in 1:size(edges, 1) loop
            if j > edgeCount then
              break;
            end if;
            if edges[j,1] == edgeB and edges[j,2] == edgeA then
              reverse := j;
              break;
            end if;
          end for;
          if reverse > 0 then
            edges[reverse,:] := edges[edgeCount,:];
            edgeCount := edgeCount - 1;
          else
            edgeCount := edgeCount + 1;
            edges[edgeCount,:] := {edgeA, edgeB};
          end if;
        end for;
      else
        count := count + 1;
        faces[count,:] := row;
      end if;
    end for;
    added := edgeCount >= 3 and count + edgeCount <= size(faces, 1);
    if added then
      for e in 1:size(edges, 1) loop
        if e > edgeCount then
          break;
        end if;
        faces[count + e,:] := {edges[e,1], edges[e,2], newVertex};
      end for;
      count := count + edgeCount;
    else
      faces := oldFaces;
      count := oldCount;
    end if;
  end extendHull;

  function closestFace "Select the nearest boundary triangle or an outward face excluding the origin"
    input Real points[:, 3];
    input Integer faces[:, 3];
    input Integer count;
    output Integer index;
    output Real weights[3];
    output Real direction[3];
    output Real lowerBound;
  protected
    Real face[3, 3];
    Real candidate[3];
    Real projection[3];
    Real normal[3];
    Real normalLength;
    Real plane;
    Real length;
    Real candidateDirection[3];
  algorithm
    index := 0;
    weights := zeros(3);
    direction := zeros(3);
    lowerBound := 0;
    for i in 1:size(faces, 1) loop
      if i > count then
        break;
      end if;
      for j in 1:3 loop
        face[j,:] := points[faces[i,j],:];
      end for;
      normal := cross(face[2,:] - face[1,:], face[3,:] - face[1,:]);
      normalLength := sqrt(normal * normal);
      if normalLength > 0 then
        normal := normal / normalLength;
        plane := normal * face[1,:];
        candidate := triangleWeights(face);
        if plane < 0 or min(candidate) > 0 then
          // For an interior projection, the plane provides its distance and direction.
          // Normalizing a barycentric sum can amplify cancellation in a shallow contact.
          length := plane;
          candidateDirection := normal;
        else
          projection := candidate * face;
          length := sqrt(projection * projection);
          candidateDirection := if length > 0 then projection / length else normal;
        end if;
        if index == 0 or length < lowerBound then
          index := i;
          lowerBound := length;
          weights := candidate;
          direction := candidateDirection;
        end if;
      end if;
    end for;
  end closestFace;

  function epa "Expand a convex polytope until support and boundary depth agree"
    input Real verticesA[:, 3];
    input Real verticesB[:, 3];
    input Real simplexA[4, 3];
    input Real simplexB[4, 3];
    input Integer simplexCount;
    input Real gjkPointA[3];
    input Real gjkPointB[3];
    input Real tolerance;
    input Integer maxIterations;
    input Real shapeA[7] = {0, 0, 0, 0, 0, 0, -2} "Collision.axialSolidSupport descriptor of A, or kind -2 for the hull of verticesA";
    input Real rotationA[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}} "Rotation from A's solid frame to the query frame";
    input Real originA[3] = {0, 0, 0} "Origin of A's solid frame in the query frame";
    input Real shapeB[7] = {0, 0, 0, 0, 0, 0, -2} "Descriptor of B, or kind -2 for the hull of verticesB";
    input Real rotationB[3, 3] = {{1, 0, 0}, {0, 1, 0}, {0, 0, 1}};
    input Real originB[3] = {0, 0, 0};
    input Integer vertexCountA;
    input Integer vertexCountB;
    output Real gap;
    output Real pointA[3];
    output Real pointB[3];
    output Real normal[3];
    output Boolean converged;
    output Real featureA[3, 3];
    output Real featureB[3, 3];
  protected
    Real seedA[5, 3];
    Real seedB[5, 3];
    Integer seedCount;
    Real pointsA[5 + maxIterations, 3];
    Real pointsB[5 + maxIterations, 3];
    Real points[5 + maxIterations, 3];
    Integer faces[2 * maxIterations + 8, 3];
    Integer initialFaces[4, 3];
    Integer faceCount;
    Integer remainder;
    Boolean valid;
    Boolean added;
    Integer vertexCount;
    Integer vertex;
    Integer nearest;
    Integer indexA;
    Integer indexB;
    Real weights[3];
    Real direction[3];
    Real supportA[3];
    Real supportB[3];
    Real lowerBound;
    Real upperBound;
  algorithm
    (seedA, seedB, seedCount) := seedPolytope(verticesA, verticesB, simplexA, simplexB,
      simplexCount, shapeA, rotationA, originA, shapeB, rotationB, originB, vertexCountA, vertexCountB);
    (initialFaces, remainder, valid) := initialTetrahedron(seedA - seedB, seedCount);
    pointA := gjkPointA;
    pointB := gjkPointB;
    gap := 0;
    normal := zeros(3);
    converged := false;
    featureA := zeros(3, 3);
    featureB := zeros(3, 3);
    if not valid then
      return;
    end if;
    pointsA := cat(1, seedA, zeros(maxIterations, 3));
    pointsB := cat(1, seedB, zeros(maxIterations, 3));
    points := pointsA - pointsB;
    vertexCount := seedCount;
    faces := cat(1, initialFaces, fill(0, size(faces, 1) - 4, 3));
    faceCount := 4;
    if remainder > 0 then
      (faces, faceCount, added) := extendHull(points, faces, faceCount, remainder);
    end if;
    indexA := 1;
    indexB := 1;
    for iteration in 1:maxIterations loop
      (nearest, weights, direction, lowerBound) := closestFace(points, faces, faceCount);
      if nearest == 0 then
        return;
      end if;
      if lowerBound >= 0 then
        gap := -lowerBound;
        normal := -direction;
        pointA := zeros(3);
        pointB := zeros(3);
        for j in 1:3 loop
          vertex := faces[nearest,j];
          featureA[j,:] := pointsA[vertex,:];
          featureB[j,:] := pointsB[vertex,:];
          pointA := pointA + weights[j] * pointsA[vertex,:];
          pointB := pointB + weights[j] * pointsB[vertex,:];
        end for;
      end if;
      vertexCount := vertexCount + 1;
      (indexA, supportA) := shapeSupport(verticesA, shapeA, rotationA, originA, direction, indexA, vertexCountA);
      (indexB, supportB) := shapeSupport(verticesB, shapeB, rotationB, originB, -direction, indexB, vertexCountB);
      pointsA[vertexCount,:] := supportA;
      pointsB[vertexCount,:] := supportB;
      points[vertexCount,:] := pointsA[vertexCount,:] - pointsB[vertexCount,:];
      upperBound := direction * points[vertexCount,:];
      if upperBound - lowerBound <= tolerance then
        converged := lowerBound >= -tolerance;
        return;
      end if;
      (faces, faceCount, added) := extendHull(points, faces, faceCount, vertexCount);
      if not added then
        return;
      end if;
    end for;
  end epa;
  annotation(Documentation(info="<html>
<p>Supply both vertex clouds in one coordinate frame. Use
<a href=\"modelica://Rumoca.Collision.ConvexPolytope.distance\">distance</a> for
nonnegative separation or
<a href=\"modelica://Rumoca.Collision.ConvexPolytope.signedDistance\">signedDistance</a>
to distinguish penetration from touching. For an overlap test that can stop once
separation is established, see
<a href=\"modelica://Rumoca.Collision.ConvexPolytope.contact\">contact</a>.</p>
<p>Check <code>converged</code> before reading the witnesses. The absolute tolerance has
the same units as the vertices, so changing the length unit changes the physical
meaning of the default.</p>
</html>"));
end ConvexPolytope;
