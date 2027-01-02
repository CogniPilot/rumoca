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

  function groundSphereSamples "Ordered contact witnesses for body-mounted spheres against z = 0"
    input Integer attachment[:] "One body index per set of spheres";
    input Real sample[size(attachment,1),:,3] "Sphere centres in each body's coordinates";
    input Real radius(min=0,unit="m") "Common sphere radius";
    input Real origin[:,3] "World-space body origins";
    input Real rotation[size(origin,1),3,3] "Body-to-world orientations";
    output Real point[size(sample,1)*size(sample,2),3] "Midpoints of the sphere and ground witnesses";
    output Real normal[size(point,1),3];
    output Real gap[size(point,1)] "Signed sphere-to-plane distances";
    output Integer body[size(point,1)];
    output Integer count;
  protected
    Real centre[3];
  algorithm
    point := zeros(size(point,1),3);
    normal := {{0.0,0.0,1.0} for i in 1:size(point,1)};
    gap := zeros(size(gap,1));
    body := fill(1,size(body,1));
    count := 0;
    for setIndex in 1:size(attachment,1) loop
      for sampleIndex in 1:size(sample,2) loop
        centre := origin[attachment[setIndex],:]
          + rotation[attachment[setIndex],:,:]*sample[setIndex,sampleIndex,:];
        if centre[3] < radius then
          count := count + 1;
          gap[count] := centre[3]-radius;
          point[count,:] := {centre[1],centre[2],0.5*gap[count]};
          body[count] := attachment[setIndex];
        end if;
      end for;
    end for;
  end groundSphereSamples;

  function roundedHullWitness "Support point of a sphere-swept vertex hull against a plane"
    input Real vertices[:,3] "Vertices in the collider's body frame";
    input Real origin[3] "World position of the body frame";
    input Real rotation[3,3] "Body-to-world rotation";
    input Real normal[3] "Unit normal pointing out of the terrain";
    input Real offset "Plane equation normal*p + offset = 0";
    input Real radius(min=0) "Sweep radius, zero for a polytope";
    input Integer firstVertex = 1;
    input Integer lastVertex = size(vertices,1);
    output Real point[3] "Hull-side witness in world coordinates";
    output Real gap "Signed distance to the plane";
  protected
    Real bodyNormal[3];
    Real projection;
    Real minimum;
    Integer support;
  algorithm
    assert(firstVertex>=1 and firstVertex<=lastVertex and lastVertex<=size(vertices,1),
      "A collision hull needs a nonempty vertex range within its table");
    bodyNormal := transpose(rotation)*normal;
    support := firstVertex;
    minimum := bodyNormal*vertices[firstVertex,:];
    for i in firstVertex+1:lastVertex loop
      projection := bodyNormal*vertices[i,:];
      if projection < minimum then
        support := i;
        minimum := projection;
      end if;
    end for;
    point := origin+rotation*vertices[support,:]-radius*normal;
    gap := offset+normal*origin+minimum-radius;
  end roundedHullWitness;

  function roundedHullContacts "Collect the closest rounded hull witnesses against a fixed plane"
    input Real vertices[:,:,3] "Body-local vertices, padding short hulls with their last vertex";
    input Integer attachment[:] "One-based body index of each hull";
    input Real center[size(attachment,1),3] "Body-local bounding sphere centers";
    input Real bound[size(attachment,1)] "Bounding radii including the sweeps";
    input Real sweep[size(attachment,1)] "Radius of each hull sweep";
    input Real position[:,3];
    input Real rotation[size(position,1),3,3];
    input Real planeNormal[3] "Unit normal pointing out of the plane";
    input Real offset "Plane equation planeNormal*p + offset = 0";
    input Real margin(min=0);
    input Integer capacity(min=1);
    input Real minimumReportedGap = -Modelica.Constants.inf;
    input Real packedVertices[:,3] = zeros(1,3) "Optional packed table with an unused sentinel row";
    input Integer vertexStart[size(attachment,1)+1] = fill(1,size(attachment,1)+1)
      "One-based start of each packed hull followed by an end sentinel";
    output Real point[capacity,3];
    output Real gap[capacity];
    output Integer body[capacity];
    output Integer count;
    output Real minimumGap;
  protected
    Real lowerBound;
    Real witness[3];
    Real distance;
    Integer link;
    Integer slot;
  algorithm
    point := zeros(capacity,3);
    gap := zeros(capacity);
    body := fill(1,capacity);
    count := 0;
    minimumGap := Modelica.Constants.inf;
    for i in 1:size(attachment,1) loop
      link := attachment[i];
      lowerBound := offset+planeNormal*(position[link,:]+rotation[link,:,:]*center[i,:])-bound[i];
      if lowerBound <= margin or lowerBound < minimumGap then
        if size(packedVertices,1)>1 then
          (witness,distance) := roundedHullWitness(packedVertices,position[link,:],
            rotation[link,:,:],planeNormal,offset,sweep[i],vertexStart[i],vertexStart[i+1]-1);
        else
          (witness,distance) := roundedHullWitness(vertices[i,:,:],position[link,:],
            rotation[link,:,:],planeNormal,offset,sweep[i]);
        end if;
        minimumGap := min(minimumGap,distance);
        if distance <= margin then
          distance := max(minimumReportedGap,distance);
          if count < capacity or distance < gap[capacity] then
            count := min(count+1,capacity);
            slot := count;
            for preceding in capacity-1:-1:1 loop
              if preceding < slot then
                if distance >= gap[preceding] then
                  break;
                end if;
                point[slot,:] := point[preceding,:];
                gap[slot] := gap[preceding];
                body[slot] := body[preceding];
                slot := preceding;
              end if;
            end for;
            point[slot,:] := witness;
            gap[slot] := distance;
            body[slot] := link;
          end if;
        end if;
      end if;
    end for;
  end roundedHullContacts;

  function supportVertex "Maximize projection along a direction by climbing a convex hull's adjacency graph"
    input Real vertices[:, 3];
    input Real edgeStart[size(vertices, 1) + 1] "Exactly represented one-based adjacency offsets";
    input Real neighbor[:] "Exactly represented one-based neighboring vertices, in stable order";
    input Integer firstVertex;
    input Real direction[3];
    output Integer vertex;
    output Real best;
  protected
    Real projection;
    Integer prior;
    Integer edge;
    Integer limit;
    Integer adjacent;
  algorithm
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
  end supportVertex;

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
    Integer vertex;
  algorithm
    (point, gap, count, vertex) := contactsWithSupport(vertices, edgeStart, neighbor,
      firstVertex, meshOrigin, meshRotation, meshRadius, planeOrigin, planeNormal, margin);
  end contacts;

  function contactsWithSupport "Also return the original support vertex for a finite plane clip"
    input Real vertices[:, 3];
    input Real edgeStart[size(vertices, 1) + 1];
    input Real neighbor[:];
    input Integer firstVertex;
    input Real meshOrigin[3];
    input Real meshRotation[3, 3];
    input Real meshRadius(unit = "m");
    input Real planeOrigin[3];
    input Real planeNormal[3] "Unit outward normal in world coordinates";
    input Real margin(unit = "m") = 0;
    output Real point[3, 3];
    output Real gap[3](each unit = "m");
    output Real count;
    output Integer vertex "Zero if the broad phase did not query a support vertex";
  protected
    Real centerGap;
    Real direction[3];
    Real best;
    Real witness[3];
    Integer prior;
    Integer edge;
    Integer limit;
    Integer active;
  algorithm
    point := zeros(3, 3);
    gap := zeros(3);
    count := 0;
    vertex := 0;
    centerGap := planeNormal * (meshOrigin - planeOrigin);
    if centerGap - meshRadius > margin then
      return;
    end if;
    direction := -transpose(meshRotation) * planeNormal;
    (vertex, best) := supportVertex(vertices, edgeStart, neighbor, firstVertex, direction);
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
  end contactsWithSupport;

  function contactBatch "Contact manifolds for convex meshes sharing an infinite plane"
    input Real vertices[:, 3] "Packed convex hull vertices";
    input Real edgeStart[size(vertices, 1) + 1] "One-based offsets into the packed adjacency list";
    input Real neighbor[:] "One-based neighbor indices in the packed vertex table";
    input Integer firstVertex[:] "First support-search vertex for each mesh";
    input Integer bodyIndex[size(firstVertex, 1)] "Owner of each mesh";
    input Real meshMount[size(firstVertex, 1), 3] "Mesh origin in its body frame";
    input Real meshOrientation[size(firstVertex, 1), 4] "Mesh-to-body rotation quaternion";
    input Real meshRadius[size(firstVertex, 1)] "Conservative radii about mesh origins";
    input Real bodyOrigin[:, 3];
    input Real bodyRotation[size(bodyOrigin, 1), 3, 3] "Body-to-world rotations";
    input Real planeOrigin[3];
    input Real planeNormal[3];
    input Real margin = 0;
    output Real point[size(firstVertex, 1), 3, 3];
    output Real gap[size(firstVertex, 1), 3];
    output Real count[size(firstVertex, 1)];
  protected
    Integer meshCount = size(firstVertex, 1);
    Real meshOrigin[3];
    Real meshRotation[3, 3];
    Real localPoint[3, 3];
    Real localGap[3];
    Real localCount;
    Integer body;
  algorithm
    point := zeros(meshCount, 3, 3);
    gap := zeros(meshCount, 3);
    count := zeros(meshCount);
    for mesh in 1:meshCount loop
      body := bodyIndex[mesh];
      meshOrigin := bodyOrigin[body,:] + bodyRotation[body,:,:] * meshMount[mesh,:];
      if planeNormal * (meshOrigin - planeOrigin) - meshRadius[mesh] <= margin then
        meshRotation := bodyRotation[body,:,:] * Rumoca.LieGroups.SO3.Quat.to_DCM(meshOrientation[mesh,:]);
        (localPoint, localGap, localCount) := contacts(vertices, edgeStart, neighbor,
          firstVertex[mesh], meshOrigin, meshRotation, meshRadius[mesh], planeOrigin, planeNormal, margin);
        point[mesh,:,:] := localPoint;
        gap[mesh,:] := localGap;
        count[mesh] := localCount;
      end if;
    end for;
  end contactBatch;
  annotation(Documentation(info="<html>
<p>Supply convex vertices in the order used by their adjacency table, a conservative
radius around the mesh origin and a unit plane normal in world coordinates.
<a href=\"modelica://Rumoca.Collision.MeshPlane.contacts\">contacts</a> returns up to
three samples. Use
<a href=\"modelica://Rumoca.Collision.MeshPlane.contactBatch\">contactBatch</a> for
several meshes against the same plane.</p>
</html>"));
end MeshPlane;
