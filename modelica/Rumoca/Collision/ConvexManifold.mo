// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
package ConvexManifold "Clip incident contact features against a finite reference polygon"
  function clip "Return up to four witness pairs from an incident polygon or edge"
    input Real reference[:, 3] "Ordered vertices of the reference polygon";
    input Integer referenceCount "Active vertices in the reference polygon";
    input Real incident[:, 3] "Ordered incident vertices, or two endpoints of an edge";
    input Integer incidentCount "Active vertices in the incident feature";
    input Real referenceNormal[3] "Unit outward normal of the reference polygon";
    input Real depth "Nonnegative penetration depth supplied by the convex query";
    input Real tolerance = 1e-12 "Distance tolerance for points on a clipping plane";
    output Real referencePoints[4, 3];
    output Real incidentPoints[4, 3];
    output Integer count;
  protected
    Real polygon[size(reference, 1) + size(incident, 1), 3];
    Real centroid[3];
    Real inward[3];
    Real inwardLength;
    Integer active;
    Integer next;
    Integer indices[4];
  algorithm
    assert(referenceCount >= 3 and referenceCount <= size(reference, 1) and
      incidentCount >= 2 and incidentCount <= size(incident, 1),
      "A convex manifold requires a reference polygon and an incident polygon or edge");
    assert(depth >= 0 and tolerance >= 0 and referenceNormal * referenceNormal > 0,
      "A convex manifold requires a valid normal and nonnegative depth and tolerance");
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
    (indices, count) := chooseContacts(polygon, active, incidentCount == 2);
    referencePoints := zeros(4, 3);
    incidentPoints := zeros(4, 3);
    for i in 1:4 loop
      if i > count then
        break;
      end if;
      incidentPoints[i,:] := polygon[indices[i],:];
      referencePoints[i,:] := incidentPoints[i,:] + depth * referenceNormal;
    end for;
    annotation(Documentation(info="<html>
<p>Clips the incident feature against the side planes of the reference polygon.
Both vertex orderings are accepted for the reference polygon. The incident
vertices retain their cyclic order. The paired reference witnesses use
the supplied penetration depth along the reference normal, as in
<a href='https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_collision_gjk.c'>MuJoCo's convex multicontact recovery</a>.</p>
<p>The polygon clip follows
<a href='https://doi.org/10.1145/360767.360802'>Sutherland and Hodgman (1974)</a>.</p>
</html>"));
  end clip;

protected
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

  function chooseContacts "Keep segment extremes or a maximum-area quadrilateral"
    input Real polygon[:, 3];
    input Integer active;
    input Boolean incidentEdge;
    output Integer indices[4];
    output Integer count;
  protected
    Integer capacity = size(polygon, 1);
    Real delta[3];
    Real areaVector[3];
    Real measure;
    Real best;
  algorithm
    indices := {1, 2, 3, 4};
    count := min(4, active);
    best := -1;
    if incidentEdge and active > 2 then
      count := 2;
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
    elseif active > 4 then
      for i in 1:capacity loop
        if i + 3 > active then
          break;
        end if;
        for j in i + 1:capacity loop
          if j + 2 > active then
            break;
          end if;
          for k in j + 1:capacity loop
            if k + 1 > active then
              break;
            end if;
            for l in k + 1:capacity loop
              if l > active then
                break;
              end if;
              areaVector := cross(polygon[k,:] - polygon[i,:], polygon[l,:] - polygon[j,:]);
              measure := areaVector * areaVector;
              if measure > best then
                best := measure;
                indices := {i, j, k, l};
              end if;
            end for;
          end for;
        end for;
      end for;
    end if;
  end chooseContacts;
end ConvexManifold;
