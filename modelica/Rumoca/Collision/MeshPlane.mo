// SPDX-License-Identifier: Apache-2.0
// Collision algorithm adapted from MuJoCo 3.11.0, engine_collision_convex.c.
// Copyright 2021 DeepMind Technologies Limited
within Rumoca.Collision;
package MeshPlane "Contact manifold for a convex hull and an infinite plane"
  function contacts
    input Real vertices[:, 3] "Convex hull vertices in their original graph order";
    input Integer edgeStart[size(vertices, 1) + 1] "One-based offsets into the adjacency list";
    input Integer neighbor[:] "One-based neighboring vertices, in stable graph order";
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
      edge := edgeStart[prior];
      limit := edgeStart[prior + 1];
      while edge < limit loop
        projection := direction * vertices[neighbor[edge], :];
        if projection > best then
          vertex := neighbor[edge];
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
    edge := edgeStart[vertex];
    limit := edgeStart[vertex + 1];
    while edge < limit and active < 3 loop
      prior := neighbor[edge];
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
