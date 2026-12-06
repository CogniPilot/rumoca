// SPDX-License-Identifier: Apache-2.0
// Collision algorithm adapted from MuJoCo 3.11.0, engine_collision_convex.c.
// Copyright 2021 DeepMind Technologies Limited
within Rumoca.Collision;
package MeshPlane "Contact manifold for a convex hull and an infinite plane"
  function contactFrame "Contact normal and two orthonormal tangents, in rows"
    // Adapted from mju_makeFrame in MuJoCo 3.11.0, engine_util_spatial.c.
    input Real normal[3] "Nonzero outward plane normal";
    output Real frame[3,3];
  protected
    Real n[3];
    Real axis[3];
    Real tangent[3];
  algorithm
    n := normal / sqrt(normal * normal);
    axis := if abs(n[2]) < 0.5 then {0,1,0} else {0,0,1};
    tangent := axis - n * (n * axis);
    frame[1,:] := n;
    frame[2,:] := tangent / sqrt(tangent * tangent);
    frame[3,:] := cross(n, frame[2,:]);
  end contactFrame;

  function contacts
    input Real vertices[:, 3] "Convex hull vertices in their original graph order";
    input Real edgeStart[size(vertices, 1) + 1] "Exactly represented one-based integer offsets into the adjacency list";
    input Real neighbor[:] "Exactly represented one-based integer neighbors, in stable graph order";
    input Integer firstVertex;
    input Real meshOrigin[3] "World position of the mesh frame";
    input Real meshRotation[3, 3] "Mesh-to-world rotation";
    input Real meshRadius(unit = "m") "Conservative radius about the mesh origin";
    input Real planeOrigin[3];
    input Real planeNormal[3] "Unit outward normal in world coordinates";
    input Real margin(unit = "m") = 0;
    output Real point[3, 3] "Midpoint of each pair of witnesses, in world coordinates";
    output Real gap[3](each unit = "m");
    output Real count "Contact count in the same evaluation as the witness coordinates";
  protected
    Real centerGap;
    Real direction[3];
    Real best;
    Real projection;
    Real witness[3];
    Integer vertex;
    Integer prior;
    Integer edge;
    Integer limit;
    Integer active;
    Integer adjacent;
  algorithm
    point := zeros(3, 3);
    gap := zeros(3);
    count := 0;
    centerGap := planeNormal * (meshOrigin - planeOrigin);
    if centerGap - meshRadius > margin then
      return;
    end if;
    direction := -transpose(meshRotation) * planeNormal;
    vertex := firstVertex;
    best := direction * vertices[vertex, :];
    prior := 0;
    while prior <> vertex loop
      prior := vertex;
      // Decode only entries visited by the support search. Passing the static
      // tables as Float64 also avoids converting every entry at the FMI boundary.
      edge := integer(edgeStart[prior]);
      limit := integer(edgeStart[prior + 1]);
      while edge < limit loop
        adjacent := integer(neighbor[edge]);
        projection := direction * vertices[adjacent, :];
        if projection > best then
          vertex := adjacent;
          best := projection;
        end if;
        edge := edge + 1;
      end while;
    end while;
    witness := meshOrigin + meshRotation * vertices[vertex, :];
    gap[1] := planeNormal * (witness - planeOrigin);
    if gap[1] > margin then
      gap[1] := 0;
      return;
    end if;
    point[1, :] := witness - 0.5 * gap[1] * planeNormal;
    active := 1;

    // Adjacent hull vertices can support two more contacts. Keep their order
    // and the spacing criterion relative to the first contact.
    edge := integer(edgeStart[vertex]);
    limit := integer(edgeStart[vertex + 1]);
    while edge < limit and active < 3 loop
      prior := integer(neighbor[edge]);
      if direction * vertices[prior, :] > centerGap - margin then
        witness := meshOrigin + meshRotation * vertices[prior, :];
        if sqrt((witness - point[1, :]) * (witness - point[1, :])) >= 0.3 * meshRadius then
          active := active + 1;
          gap[active] := planeNormal * (witness - planeOrigin);
          point[active, :] := witness - 0.5 * gap[active] * planeNormal;
        end if;
      end if;
      edge := edge + 1;
    end while;
    count := active;
  end contacts;
end MeshPlane;
